#
# Copyright (C) 2013-2018 University of Amsterdam
#
# This program is free software: you can redistribute it and/or modify
# it under the terms of the GNU General Public License as published by
# the Free Software Foundation, either version 2 of the License, or
# (at your option) any later version.
#
# This program is distributed in the hope that it will be useful,
# but WITHOUT ANY WARRANTY; without even the implied warranty of
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
# GNU General Public License for more details.
#
# You should have received a copy of the GNU General Public License
# along with this program.  If not, see <http://www.gnu.org/licenses/>.
#

# Modified by Quentin Sénant, 2026: fitted equations and executable percentile formulas.

#still to do: multinomial, ordinal, negative binomial, quasi

GeneralizedLinearModelInternal <- function(jaspResults, dataset = NULL, options, ...) {
  if (options[["family"]] == "binomial") {
    ready <- (options[["dependent"]] != "" && options[["weights"]] != "")

  } else {
    ready <- options[["dependent"]] != ""
  }

  rawDataset <- dataset
  if (ready) {
    dataset <- .glmReadData(dataset, options)
    .glmCheckDataErrors(dataset, options)
  }

  #output tables
  .glmModelSummaryTable(jaspResults, dataset, options, ready, position = 1)
  .glmModelFitTable(    jaspResults, dataset, options, ready, position = 2)
  .glmEstimatesTable(   jaspResults, dataset, options, ready, position = 3)

  #Brant test
  # Only trigger the Brant test for ordinal logistic regression
  isOrdinal <- options[["family"]] == "other" && options[["otherGlmModel"]] == "ordinalLogistic"
  #both checks below necessary, switching model hides checkbox but does not reset
  if (isOrdinal && isTRUE(options[["brantTest"]])) {
    .glmBrantTable(jaspResults, dataset, options, ready, position = 4)
  }
  if (options$family == "other") return()

  # fitted model equations and conditional distribution
  .glmEquationTable(    jaspResults, dataset, options, ready, position = 4)
  .glmDistributionTable(jaspResults, dataset, options, ready, position = 5)

  .glmPercentileTable(jaspResults, dataset, options, ready, position = 6)


  #diagnostic tables and plots
  .glmDiagnostics(jaspResults, dataset, options, ready, position = 8)

  # Model plot and estimated marginal means / contrasts
  .glmPredictionPlot(jaspResults, dataset, options, ready, position = 9)
  .glmEmm(jaspResults, dataset, options, ready, position = 10)
  if (ready && !is.null(jaspResults[["glmModels"]])) {
    fit <- jaspResults[["glmModels"]][["object"]][["fullModel"]]
    dispersion <- .glmDispersionModelOutput(jaspResults, fit, dataset, options)
    .glmAssumptionOverview(jaspResults, fit, dataset, options, dispersion)
    .glmFormulaExportTable(jaspResults, dataset, options, ready, position = 7, dispersion = dispersion)
    .glmSaveNormColumns(jaspResults, fit, dataset, rawDataset, options, dispersion)
    .glmIndividualOutput(jaspResults, fit, dataset, options, dispersion)
    .glmNormCasesOutput(jaspResults, fit, dataset, options, dispersion)
    .glmPercentilePlotOutput(jaspResults, fit, dataset, options, dispersion)
    .glmMultiClusterOutput(jaspResults,fit,dataset,options)
    .glmAMEOutput(jaspResults, fit, dataset, options)
    .glmCVOutput(jaspResults, fit, dataset, options)
    .glmComparisonOutput(jaspResults, fit, dataset, options, dispersion)
  }


  if (options[["residualsSavedToData"]] && options[["residualsSavedToDataColumn"]] != "" && is.null(jaspResults[["residualsSavedToDataColumn"]]))
    .regressionExportResiduals(jaspResults, jaspResults[["glmModels"]][["object"]][["fullModel"]], dataset, options)

  if (options[["predictionsSavedToData"]] && options[["predictionsSavedToDataColumn"]] != "" && is.null(jaspResults[["predictionsSavedToDataColumn"]]))
    .regressionExportPredictions(jaspResults, jaspResults[["glmModels"]][["object"]][["fullModel"]], dataset, options)


  return()
}

# Function to read data
.glmReadData <- function(dataset, options) {
  numericVars  <- unlist(c(options[["covariates"]], options[["weights"]], options[["offset"]]))
  numericVars  <- numericVars[numericVars != ""]
  factorVars   <- options[["factors"]]
  factorVars   <- factorVars[factorVars != ""]
  dependentVar <- options[["dependent"]]
  dependentVar <- dependentVar[dependentVar != ""]

  clusterVars <- if (.glmOption(options,"glmCovariance","model")=="multiCluster" && options$family!="other") unique(as.character(unlist(options$glmClusters))) else character()
  clusterVars <- clusterVars[nzchar(clusterVars)]
  return(
    excludeNaListwise(dataset, columns = c(numericVars, factorVars, dependentVar, clusterVars, recursive = TRUE))
  )
}

# Function to check errors when reading data
.glmCheckDataErrors <- function(dataset, options){

  if (length(options[["factors"]]) == 0)
    nFactorParameters <- 0
  else
    nFactorParameters <- sum(apply(dataset[options[["factors"]]], 2, function(x) length(unique(x)))) - length(options[["factors"]])

  if (length(options[["covariates"]]) == 0) {
    nCovariateParameters <- 0
  }
  else {
    nCovariateParameters <- length(options[["covariates"]])
    # varCovData check requires 2+ covariates to compute covariance matrix
    errorTypes <- c("observations", "infinity", "variance")
    if (length(options[["covariates"]]) >= 2)
      errorTypes <- c(errorTypes, "varCovData")
    .hasErrors(dataset,
               type = errorTypes,
               all.target = options[["covariates"]],
               observations.amount  = "< 2",
               exitAnalysisIfErrors = TRUE)
  }

  nParameters <- options[["interceptTerm"]] + nFactorParameters + nCovariateParameters
  if (nrow(dataset) < nParameters)
    .quitAnalysis("The dataset contains fewer observations than the number of parameters (after excluding NAs/NaN/Inf).")

  if (options[["weights"]] != "")
    .hasErrors(dataset,
               type = "limits",
               limits.target = options[["weights"]],
               limits.min = 0,
               limits.max = Inf,
               exitAnalysisIfErrors = TRUE)

  if (length(options$factors) != 0)
    .hasErrors(dataset,
               type = "factorLevels",
               factorLevels.target  = options$factors,
               factorLevels.amount  = '< 2',
               exitAnalysisIfErrors = TRUE)

  if (options[["family"]] == "bernoulli") {

    if (length(levels(dataset[, options[["dependent"]]])) != 2)
      .quitAnalysis(gettext("The Bernoulli family requires the dependent variable to be a factor with 2 levels."))

  } else if (options[["family"]] == "binomial") {

    if (any(dataset[, options[["weights"]]] == 0))
      .quitAnalysis(gettext("The Binomial family requires the weights variable (i.e. total number of trials) to be non-zero."))

    if (any(dataset[, options[["dependent"]]] < 0) || any(dataset[, options[["dependent"]]] > 1))
      .quitAnalysis(gettext("The Binomial family requires the dependent variable (i.e. proportion of successes) to be between 0 and 1 (inclusive)."))

    if (any(dataset[, options[["weights"]]] < 0) || any(!.is.wholenumber(dataset[, options[["weights"]]])))
      .quitAnalysis(gettext("The Binomial family requires the weights variable (i.e. total number of trials) to be an integer."))

  } else if (options[["family"]] %in% c("gamma", "inverseGaussian")) {

    if (any(dataset[, options[["dependent"]]] <= 0))
      .quitAnalysis(gettext("The Gamma family and the Inverse Gaussian family require the dependent variable to be positive."))

  } else if (options[["family"]] == "poisson") {

    if (any(dataset[, options[["dependent"]]] < 0 | any(!.is.wholenumber(dataset[, options[["dependent"]]]))))
      .quitAnalysis(gettext("The Poisson family requires the dependent variable to be an integer."))

  } else if (options[["family"]] == "gaussian") {

    if (options[["link"]] == "log" & any(dataset[[options[["dependent"]]]] <= 0))
      .quitAnalysis(gettextf("The Gaussian family with the log link requires the dependent variable to be positive."))

    if (!is.numeric(dataset[, options[["dependent"]]]))
      .quitAnalysis(gettextf("The Gaussian family requires the dependent variable to be a numerical variable."))
  } else if (options[["family"]] == "other") {
    if (options[["otherGlmModel"]] == "multinomialLogistic" && nlevels(dataset[[options[["dependent"]]]]) < 3) {
      .quitAnalysis(gettext("Multinomial logistic regression requires the dependent variable to be a factor with at least 3 levels."))
    } else if (options[["otherGlmModel"]] == "ordinalLogistic" && nlevels(dataset[[options[["dependent"]]]]) < 3) {
      .quitAnalysis(gettext("Ordinal logistic regression requires the dependent variable to be a factor with at least 3 levels."))
    } else if (options[["otherGlmModel"]] == "firthLogistic" && nlevels(dataset[[options[["dependent"]]]]) != 2) {
      .quitAnalysis(gettext("Firth logistic regression requires the dependent variable to be a factor with 2 levels."))
    }
  }
}

# Model Summary Table
# families with an estimated dispersion parameter compare H1 and H0 with an F-test instead of a chi-squared test
.glmUsesFTest <- function(options) {
  !options[["family"]] %in% c("bernoulli", "binomial", "poisson", "other")
}

# Descriptive fit indices. H0 may include nuisance terms.
.glmExplainedDeviance <- function(nullModel, fullModel) {
  d0 <- stats::deviance(nullModel)
  d1 <- stats::deviance(fullModel)
  if (!is.finite(d0) || d0 <= 0 || !is.finite(d1)) return(NA_real_)
  1 - d1 / d0
}

# Classical (possibly weighted) centred R-squared, for identity-link Gaussian
# models with an intercept and no offset. Use the intercept-only null deviance.
.glmGaussianR2 <- function(fit) {
  out <- c(r2 = NA_real_, adjusted = NA_real_)
  if (!identical(stats::family(fit)$family, "gaussian") ||
      !identical(stats::family(fit)$link, "identity") ||
      attr(stats::terms(fit), "intercept") != 1L ||
      (!is.null(fit$offset) && any(fit$offset != 0))) return(out)
  d0 <- fit$null.deviance
  df0 <- fit$df.null
  df1 <- fit$df.residual
  if (!is.finite(d0) || d0 <= 0 || !is.finite(fit$deviance)) return(out)
  out["r2"] <- 1 - fit$deviance / d0
  if (df0 > 0 && df1 > 0) out["adjusted"] <- 1 - (fit$deviance / df1) / (d0 / df0)
  out
}

# Exponentiation of a single design-column coefficient is not a general
# marginal effect, especially with interactions or non-treatment contrasts.
.glmLinkEffectLabel <- function(familyName, link) {
  if (familyName == "other") return(NULL)
  if (link == "logit" && familyName %in% c("bernoulli", "binomial")) return(gettext("Odds ratio"))
  if (link == "cloglog" && familyName %in% c("bernoulli", "binomial")) return(gettext("Ratio of −log(1 − p)"))
  if (link != "log") return(NULL)
  if (familyName %in% c("bernoulli", "binomial")) return(gettext("Risk ratio"))
  if (familyName == "poisson") return(gettext("Expected count ratio"))
  gettext("Ratio of means")
}

.glmModelSummaryTable <- function(jaspResults, dataset, options, ready, position) {
  if (!is.null(jaspResults[["modelSummary"]])) {
    return()
  }

  if (!ready) {
    modelSummary <- createJaspTable(gettext("Model Summary"))
  }
  else {
    modelSummary <- createJaspTable(gettextf("Model Summary - %s", options[['dependent']]))
  }

  dependList <- c("dependent", "family", "link", "modelTerms", "interceptTerm", "weights", "offset", "otherGlmModel",
                  "glmExplainedDeviance", "glmCovariance", "glmClusters", "glmClusters.types")
  modelSummary$dependOn(dependList)
  modelSummary$position <- position
  modelSummary$showSpecifiedColumnsOnly <- TRUE

  modelSummary$addColumnInfo(name = "mod", title = gettext("Model"),    type = "string")
  modelSummary$addColumnInfo(name = "dev", title = gettext("Deviance"), type = "number")
  modelSummary$addColumnInfo(name = "dof", title = gettext("Residual df"), type = "integer")
  modelSummary$addColumnInfo(name = "aic", title = gettext("AIC"),      type = "number")
  modelSummary$addColumnInfo(name = "bic", title = gettext("BIC"),      type = "number")
  modelSummary$addColumnInfo(name = "chi", title = if (.glmUsesFTest(options)) gettext("F") else "\u03A7\u00B2", type = "number")
  # the Firth model comparison needs a separate overhaul, so its df is not reported (yet)
  if (!(options[["family"]] == "other" && options[["otherGlmModel"]] == "firthLogistic"))
    modelSummary$addColumnInfo(name = "ddf", title = gettext("df"),     type = "integer")
  modelSummary$addColumnInfo(name = "pvl", title = gettext("p"),        type = "pvalue")

  if (options[["family"]] != "other" && isTRUE(.glmOption(options, "glmExplainedDeviance", TRUE)))
    modelSummary$addColumnInfo(name = "explainedDev", title = gettext("Explained deviance"), type = "number")
  showR2 <- options[["family"]] == "gaussian" && options[["link"]] == "identity" &&
    isTRUE(options[["interceptTerm"]]) &&
    !nzchar(.glmOption(options, "offset", ""))
  if (showR2) {
    modelSummary$addColumnInfo(name = "r2", title = gettext("R²"), type = "number")
    modelSummary$addColumnInfo(name = "adjR2", title = gettext("Adjusted R²"), type = "number")
  }

  jaspResults[["modelSummary"]] <- modelSummary
  .glmModelSummaryTableFill(jaspResults, dataset, options, ready)

  return()
}

.glmModelSummaryTableFill <- function(jaspResults, dataset, options, ready) {
  if (ready) {
    # compute glm models
    glmModels <- .glmComputeModel(jaspResults, dataset, options)
    hasNuisance <- .hasNuisance(options)
    if (hasNuisance) {
      if ((options[["family"]] == "other") & (options[["otherGlmModel"]] %in% c("multinomialLogistic", "ordinalLogistic")))
        termsNullModel <- rownames(VGAM::coef(VGAM::summaryvglm(glmModels[["nullModel"]])))
      else if (options[["otherGlmModel"]] == "firthLogistic")
        termsNullModel <- names(coef((glmModels[["nullModel"]])))
      else
        termsNullModel <- rownames(coef(summary(glmModels[["nullModel"]])))
      nuisanceTerms <- jaspBase::gsubInteractionSymbol(termsNullModel[!grepl("(Intercept)", termsNullModel, fixed = TRUE)])
      message <- gettextf("Null model contains nuisance parameters: %s.",
                          paste(nuisanceTerms, collapse = ", "))
      jaspResults[["modelSummary"]]$addFootnote(message)
    }

    multiCluster <- options[["family"]] != "other" && .glmOption(options,"glmCovariance","model")=="multiCluster"
    if (multiCluster) {
      jaspResults[["modelSummary"]]$addFootnote(gettext("Likelihood and information criteria describe the working GLM. The independence-based nested-model test is withheld; see cluster-robust joint Wald tests."))
    } else if (options[["family"]] != "other" && .glmOption(options, "glmCovariance", "model") != "model")
      jaspResults[["modelSummary"]]$addFootnote(gettext("Model comparison uses the original model-based test, not robust covariance."))

    # compare the nested models (null vs full) with a likelihood ratio test, or an F-test if the dispersion is estimated
    if (.glmUsesFTest(options)) {
      testType <- "F"
      pvalName <- "Pr(>F)"
      jaspResults[["modelSummary"]]$addFootnote(gettextf("The denominator degrees of freedom are the residual degrees of freedom of %s.", "H₁"))
    } else {
      testType <- "Chisq"
      pvalName <- "Pr(>Chi)"
    }

    if (options[["family"]] == "other") {
      if (options[["otherGlmModel"]] == "firthLogistic") {
        devNullModel <- glmModels[["nullModel"]][["loglik"]]["full"]*-2
        aicNullModel <- devNullModel + 2*glmModels[["nullModel"]][["df"]]
        bicNullModel <- devNullModel + log(nobs(glmModels[["nullModel"]]))*glmModels[["nullModel"]][["df"]]
        dofNullModel <- glmModels[["nullModel"]][["n"]] - glmModels[["nullModel"]][["df"]]

        devFullModel <- glmModels[["fullModel"]][["loglik"]]["full"]*-2
        aicFullModel <- devFullModel + 2*glmModels[["fullModel"]][["df"]]
        bicFullModel <- devFullModel + log(nobs(glmModels[["fullModel"]]))*glmModels[["fullModel"]][["df"]]
        dofFullModel <- glmModels[["fullModel"]][["n"]] - glmModels[["fullModel"]][["df"]]

        chiValue     <- devNullModel - devFullModel
        pValue       <- 1 - pchisq(chiValue, glmModels[["fullModel"]][["df"]])
      }
      else {
        devNullModel <- VGAM::deviance(glmModels[["nullModel"]])
        aicNullModel <- VGAM::AIC(glmModels[["nullModel"]])
        bicNullModel <- VGAM::BIC(glmModels[["nullModel"]])
        dofNullModel <- VGAM::df.residual(glmModels[["nullModel"]])

        devFullModel <- VGAM::deviance(glmModels[["fullModel"]])
        aicFullModel <- VGAM::AIC(glmModels[["fullModel"]])
        bicFullModel <- VGAM::BIC(glmModels[["fullModel"]])
        dofFullModel <- VGAM::df.residual(glmModels[["fullModel"]])

        anovaRes     <- VGAM::anova.vglm(glmModels[["nullModel"]], glmModels[["fullModel"]], type = 1)
        chiValue     <- devNullModel - devFullModel
        pValue       <- anovaRes[["Pr(>Chi)"]][[2]]
      }
    } else {
      devNullModel <- glmModels[["nullModel"]][["deviance"]]
      aicNullModel <- glmModels[["nullModel"]][["aic"]]
      bicNullModel <- BIC(glmModels[["nullModel"]])
      dofNullModel <- glmModels[["nullModel"]][["df.residual"]]

      devFullModel <- glmModels[["fullModel"]][["deviance"]]
      aicFullModel <- glmModels[["fullModel"]][["aic"]]
      bicFullModel <- BIC(glmModels[["fullModel"]])
      dofFullModel <- glmModels[["fullModel"]][["df.residual"]]

      anovaRes     <- anova(glmModels[["nullModel"]], glmModels[["fullModel"]],
                            test = testType)
      # for the chi-squared test the statistic is the difference in deviance
      chiValue     <- if (testType == "F") anovaRes$F[[2]] else anovaRes$Deviance[[2]]
      pValue       <- anovaRes[[pvalName]][[2]]
    }

    if (multiCluster) { chiValue <- NA_real_; pValue <- NA_real_ }
    rows <- list(
      list(mod = "H\u2080",
           dev = devNullModel,
           aic = aicNullModel,
           bic = bicNullModel,
           dof = dofNullModel,
           chi = "",
           ddf = "",
           pvl = ""),
      list(mod = "H\u2081",
           dev = devFullModel,
           aic = aicFullModel,
           bic = bicFullModel,
           dof = dofFullModel,
           chi = chiValue,
           ddf = dofNullModel - dofFullModel,
           pvl = pValue)
    )
    if (options[["family"]] != "other" && isTRUE(.glmOption(options, "glmExplainedDeviance", TRUE))) {
      rows[[2L]]$explainedDev <- .glmExplainedDeviance(glmModels[["nullModel"]], glmModels[["fullModel"]])
      jaspResults[["modelSummary"]]$addFootnote(gettext("Explained deviance is relative to the displayed reference model."))
    }
    if (options[["family"]] == "gaussian" && options[["link"]] == "identity" &&
        isTRUE(options[["interceptTerm"]]) &&
        !nzchar(.glmOption(options, "offset", ""))) {
      for (i in seq_along(rows)) {
        vals <- .glmGaussianR2(glmModels[[if (i == 1L) "nullModel" else "fullModel"]])
        rows[[i]]$r2 <- unname(vals["r2"])
        rows[[i]]$adjR2 <- unname(vals["adjusted"])
      }
      jaspResults[["modelSummary"]]$addFootnote(gettext("The intercept-only model is the reference for R-squared."))
    }
  } else {
    rows <- list(
      list(mod = "H\u2080"),
      list(mod = "H\u2081")
    )
  }
  jaspResults[["modelSummary"]]$addRows(rows)
}

# Model fit table
.glmModelFitTable <- function(jaspResults, dataset, options, ready, position) {
  if (!is.null(jaspResults[["modelFitTable"]]) || (!options[["devianceGoodnessOfFit"]] & !options[["pearsonGoodnessOfFit"]])) {
    return()
  }

  modelFitTable <- createJaspTable(gettext("Model Fit"))


  modelFitTable$dependOn(optionsFromObject   = jaspResults[["modelSummary"]],
                         options             = c("devianceGoodnessOfFit", "pearsonGoodnessOfFit"))

  modelFitTable$position <- position
  modelFitTable$showSpecifiedColumnsOnly <- TRUE

  modelFitTable$addColumnInfo(name = "gofType",   title = "",                    type = "string")
  modelFitTable$addColumnInfo(name = "gof",       title = gettext("Statistic"),  type = "number")
  modelFitTable$addColumnInfo(name = "dof",       title = gettext("df"),         type = "integer")
  modelFitTable$addColumnInfo(name = "pval",      title = gettext("p"),          type = "pvalue")

  jaspResults[["modelFitTable"]] <- modelFitTable
  .glmModelFitTableFill(jaspResults, dataset, options, ready)

  return()
}

.glmModelFitTableFill <- function(jaspResults, dataset, options, ready) {
  if (!ready)
    return()

  # compute glm models
  glmModels <- .glmComputeModel(jaspResults, dataset, options)
  modelObj  <- glmModels[["fullModel"]]

  if (options[["family"]] == "other" && options[["otherGlmModel"]] == "firthLogistic") {
    dev <- modelObj[["loglik"]]["full"]*-2
    pearsonResid <- (modelObj[['y']] - modelObj[["predict"]])/sqrt(modelObj[["predict"]]*(1-modelObj[["predict"]]))
    pearson <- sum(pearsonResid^2)
    dof <- modelObj[["n"]] - modelObj[["df"]]

  } else {

    if (options[["family"]] == "other")
      pearson <- sum(VGAM::residuals(modelObj, type = "pearson")^2)
    else
      pearson <- sum(residuals(modelObj, type = "pearson")^2)
    dev <- deviance(modelObj)
    dof <- df.residual(modelObj)
  }

  multiCluster <- options[["family"]]!="other" && .glmOption(options,"glmCovariance","model")=="multiCluster"
  useChiSquare <- !multiCluster && .glmChiSquareGofAvailable(modelObj, options[["family"]])
  if (multiCluster) jaspResults[["modelFitTable"]]$addFootnote(gettext("Independence-based goodness-of-fit p-values are withheld for cluster-robust inference."))
  if (!useChiSquare) {
    jaspResults[["modelFitTable"]]$addFootnote(gettext("Chi-square tests require suitable count data and expected frequencies. Use bootstrap diagnostics where available."))
  } else {
    jaspResults[["modelFitTable"]]$addFootnote(gettext("Chi-square tests assume independent counts and expected frequencies of at least five."))
  }

  if (options[["devianceGoodnessOfFit"]]) {
    jaspResults[["modelFitTable"]]$addRows(
      list(gofType = "Deviance",
           gof     = dev,
           dof     = dof,
           pval    = if (useChiSquare) pchisq(dev, df = dof, lower.tail = FALSE) else NA_real_)
    )
  }

  if (options[["pearsonGoodnessOfFit"]]) {
    jaspResults[["modelFitTable"]]$addRows(
      list(gofType = "Pearson",
           gof     = pearson,
           dof     = dof,
           pval    = if (useChiSquare) pchisq(pearson, df = dof, lower.tail = FALSE) else NA_real_)
    )
  }
}

# GLM estimates table
.glmEstimatesTable <- function(jaspResults, dataset, options, ready, position) {
  if (!options[["coefficientEstimate"]] || !is.null(jaspResults[["estimatesTable"]]))
    return()

  estimatesTable <- createJaspTable(gettext("Coefficients"))
  estimatesTable$dependOn(optionsFromObject   = jaspResults[["modelSummary"]],
                          options             = c("coefficientEstimate", "coefficientCi", "coefficientCiLevel", "glmLinkEffects", "glmCovariance", "glmCluster", "glmClusters"))
  estimatesTable$position <- position
  estimatesTable$showSpecifiedColumnsOnly <- TRUE

  if (options[["family"]] %in% c("bernoulli", "binomial", "poisson", "other"))
    testStat <- "z"
  else
    testStat <- "t"

  if (options[["family"]] != "other" && .glmOption(options, "glmCovariance", "model") != "model") testStat <- "z"

  if (options["otherGlmModel"] == "firthLogistic")
    testStat <- "\u03A7\u00B2"

  estimatesTable$addColumnInfo(name = "param",    title = "", type = "string")
  estimatesTable$addColumnInfo(name = "est",      title = gettext("Estimate"), type = "number")
  estimatesTable$addColumnInfo(name = "se",       title = gettext("Standard Error"), type = "number")
  estimatesTable$addColumnInfo(name = "testStat", title = gettext(testStat), type = "number")
  estimatesTable$addColumnInfo(name = "pval",     title = gettext("p"), type = "pvalue")

  if (options[["coefficientCi"]]) {
    ciPercentage <- options[["coefficientCiLevel"]] * 100
    if (floor(ciPercentage) == ciPercentage)
      ciPercentage <- as.integer(ciPercentage)
    ciTitle <- paste(ciPercentage, " % ", "Confidence Interval",sep = "")
    estimatesTable$addColumnInfo(name = "ciLow",    title = gettext("Lower Bound"), type = "number", overtitle = ciTitle)
    estimatesTable$addColumnInfo(name = "ciUpp",    title = gettext("Upper Bound"), type = "number", overtitle = ciTitle)
  }

  effectLabel <- if (isTRUE(.glmOption(options, "glmLinkEffects", FALSE)))
    .glmLinkEffectLabel(options[["family"]], options[["link"]]) else NULL
  if (!is.null(effectLabel)) {
    estimatesTable$addColumnInfo(name = "linkEffect", title = effectLabel, type = "number")
    if (options[["coefficientCi"]]) {
      estimatesTable$addColumnInfo(name = "effectLow", title = gettext("Lower"), type = "number", overtitle = gettextf("%s%% CI: ratio", ciPercentage))
      estimatesTable$addColumnInfo(name = "effectHigh", title = gettext("Upper"), type = "number", overtitle = gettextf("%s%% CI: ratio", ciPercentage))
    }
    if (options[["link"]] == "log")
      estimatesTable$addColumnInfo(name = "relativeChange", title = gettext("Relative change (%)"), type = "number")
  }

  jaspResults[["estimatesTable"]] <- estimatesTable
  .glmEstimatesTableFill(jaspResults, dataset, options, ready)
}

.glmEstimatesTableFill <- function(jaspResults, dataset, options, ready) {
  if (!ready)
    return()
  # compute glm models
  glmModels <- .glmComputeModel(jaspResults, dataset, options)
  fullModel <- glmModels[["fullModel"]]

  if ((options[["family"]] == "other") & (options[["otherGlmModel"]] %in% c("multinomialLogistic", "ordinalLogistic")))
    modelSummary <- VGAM::coef(VGAM::summaryvglm(fullModel))

  if (options[["family"]] == "other" && options[["otherGlmModel"]] == "firthLogistic")
    modelSummary <- cbind(coef(fullModel), sqrt(diag(fullModel$var)), qchisq(1 - fullModel$prob, 1), fullModel$prob)

  if (options[["family"]] != "other")
    modelSummary <- coef(summary(fullModel))

  robust <- options[["family"]] != "other" && .glmOption(options, "glmCovariance", "model") != "model"
  if (robust) {
    cov <- tryCatch(.glmCovarianceMatrix(fullModel, dataset, options), error = function(e) e)
    if (inherits(cov, "error")) { jaspResults[["estimatesTable"]]$setError(conditionMessage(cov)); return() }
    b <- stats::coef(fullModel); se <- sqrt(diag(cov)); z <- b / se
    modelSummary <- cbind(b, se, z, 2 * stats::pnorm(-abs(z)))
    jaspResults[["estimatesTable"]]$addFootnote(.glmCovarianceNote(options))
  }
  rowNames <- rownames(modelSummary)

  if (options[["coefficientCi"]] && robust) {
    critical <- stats::qnorm((1 + options[["coefficientCiLevel"]]) / 2)
    coefCiSummary <- cbind(b - critical * se, b + critical * se)
  } else if (options[["coefficientCi"]]) {
    coefCiSummary <- try(confint(fullModel, level = options[["coefficientCiLevel"]]))
    if (jaspBase::isTryError(coefCiSummary)) {
      jaspResults[["estimatesTable"]]$setError("Confidence intervals not available for this model, try other predictors, families, or links.")
      return()
    }
    if (length(rowNames) == 1) coefCiSummary <- matrix(coefCiSummary, ncol = 2)
  } else {
    coefCiSummary <- matrix(nrow = length(rowNames),
                            ncol = 2,
                            data = rep(0, length(rowNames)*2))
  }

  paramDf <- data.frame(param = sapply(rowNames, jaspBase::gsubInteractionSymbol))
  colnames(modelSummary) <- c('est', 'se', 'testStat', 'pval')
  colnames(coefCiSummary) <- c('ciLow', 'ciUpp')
  estimatesTableData <- cbind(paramDf, modelSummary, coefCiSummary)
  effectLabel <- if (isTRUE(.glmOption(options, "glmLinkEffects", FALSE)))
    .glmLinkEffectLabel(options[["family"]], options[["link"]]) else NULL
  if (!is.null(effectLabel)) {
    isIntercept <- rowNames == "(Intercept)"
    ratio <- exp(estimatesTableData$est)
    ratio[isIntercept] <- NA_real_
    estimatesTableData$linkEffect <- ratio
    if (options[["coefficientCi"]]) {
      estimatesTableData$effectLow <- exp(estimatesTableData$ciLow)
      estimatesTableData$effectHigh <- exp(estimatesTableData$ciUpp)
      estimatesTableData$effectLow[isIntercept] <- NA_real_
      estimatesTableData$effectHigh[isIntercept] <- NA_real_
    }
    if (options[["link"]] == "log")
      estimatesTableData$relativeChange <- 100 * (ratio - 1)
    jaspResults[["estimatesTable"]]$addFootnote(gettext("Ratios depend on contrast coding. Interactions represent ratios of ratios."))
    if (options[["link"]] == "cloglog")
      jaspResults[["estimatesTable"]]$addFootnote(gettext("Ratio on the complementary log-log scale after exponentiation. A hazard-ratio interpretation requires an event-time model."))
    if (options[["family"]] == "poisson" && options[["link"]] == "log")
      jaspResults[["estimatesTable"]]$addFootnote(gettext("Count ratios hold the offset constant; a log-exposure offset yields rate ratios."))
  }
  jaspResults[["estimatesTable"]]$setData(estimatesTableData)

  if (options[["family"]] == "bernoulli" || (options[["family"]] == "other" && options[["otherGlmModel"]] == "firthLogistic")) {
    dv      <- options$dependent
    dvLevel <- levels(dataset[[dv]])[2]

    jaspResults[["estimatesTable"]]$addFootnote(gettextf("%1$s level '%2$s' coded as class 1.", dv, dvLevel))
  }

  if (options["family"] == "other" && options[["otherGlmModel"]] == "multinomialLogistic") {
    dv      <- options$dependent
    dvLevels <- levels(dataset[[dv]])
    dvReferenceLevel <- tail(dvLevels, 1)
    dvLevelsWithNum <- paste(paste(seq(1, length(dvLevels)), dvLevels, sep = ":"), collapse = ", ")

    jaspResults[["estimatesTable"]]$addFootnote(gettextf("%1$s levels: %2$s. '%3$s' is the reference level.", dv, dvLevelsWithNum, dvReferenceLevel))
  }

  if (options["family"] == "other" && options[["otherGlmModel"]] == "ordinalLogistic") {
    dv      <- options$dependent
    dvLevels <- paste(paste(seq(1, length(dv)), levels(dataset[[dv]]), sep = ":"), collapse = ", ")
    linearPredictors <- paste(VGAM::summaryvglm(fullModel)@misc$predictors.names, collapse = ", ")

    jaspResults[["estimatesTable"]]$addFootnote(gettextf("%1$s levels: %2$s. Linear predictors: %3$s.", dv, dvLevels, linearPredictors))
  }
}

# Fitted model equations and conditional distribution (classical GLMs)
# The design vector includes the intercept, if present, and the actual
# model-matrix columns (including contrasts and interaction terms).
.glmEquationNumber <- function(x) {
  # Keep three decimal places, but avoid displaying a non-zero estimate
  # as zero (particularly important for dispersion and CDF parameters).
  out <- trimws(formatC(x, digits = 3L, format = "f", decimal.mark = "."))
  small <- is.finite(x) & x != 0 & round(x, digits = 3L) == 0
  out[small] <- trimws(formatC(x[small], digits = 3L, format = "e", decimal.mark = "."))
  out
}

.glmEquationPrecisionNote <- function() {
  gettext("Estimates rounded to three decimals (scientific notation near zero).")
}

# MathJax expressions in the native results tables. R code remains plain text.
.glmMath <- function(tex) {
  jaspBase::mathExpression(tex)
}

# Escape arbitrary variable names before inserting them into LaTeX text.
.glmMathText <- function(x) {
  special <- c("\\" = r"{\textbackslash{}}", "{" = r"{\{}", "}" = r"{\}}",
               "_" = r"{\_}", "%" = r"{\%}", "&" = r"{\&}",
               "#" = r"{\#}", "$" = r"{\$}", "^" = r"{\textasciicircum{}}",
               "~" = r"{\textasciitilde{}}", "<" = r"{\textless{}}", ">" = r"{\textgreater{}}")
  vapply(x, function(value) {
    chars <- strsplit(value, "", fixed = TRUE)[[1L]]
    idx <- match(chars, names(special))
    chars[!is.na(idx)] <- unname(special[idx[!is.na(idx)]])
    paste0(r"{\text{}", paste(chars, collapse = ""), "}")
  }, character(1), USE.NAMES = FALSE)
}

# Convert small scientific-notation estimates into conventional math notation.
.glmMathNumber <- function(x) {
  vapply(.glmEquationNumber(x), function(value) {
    if (!grepl("e", value, fixed = TRUE)) return(value)
    parts <- strsplit(value, "e", fixed = TRUE)[[1L]]
    paste0(parts[1L], r"{\times 10^{}", as.integer(parts[2L]), "}")
  }, character(1), USE.NAMES = FALSE)
}

.glmLinkEquations <- function(link, eta = r"{\hat{\beta}^{\top}X_i}") {
  mu <- r"{\hat{\mu}_i}"
  e <- paste0(r"{\left(}", eta, r"{\right)}")
  expressions <- switch(link,
    identity = c(mu, eta),
    log = c(paste0(r"{\log }", mu), paste0(r"{\exp}", e)),
    logit = c(paste0(r"{\log\left(\frac{}", mu, "}{1-", mu, r"{}\right)}"),
              paste0(r"{\frac{1}{1+\exp\left(-}", e, r"{\right)}}")),
    probit = c(paste0(r"{\Phi^{-1}(}", mu, ")"), paste0(r"{\Phi}", e)),
    cauchit = c(paste0(r"{\tan\left[\pi(}", mu, r"{-0.5)\right]}"),
                paste0(r"{0.5+\frac{\arctan}", e, r"{} {\pi}}")),
    cloglog = c(paste0(r"{\log[-\log(1-}", mu, ")]"), paste0(r"{1-\exp[-\exp}", e, "]")),
    inverse = c(paste0(r"{\frac{1}{}", mu, "}"), paste0(r"{\frac{1}{}", e, "}")),
    sqrt = c(paste0(r"{\sqrt{}", mu, "}"), paste0(e, "^2")),
    "1/mu^2" = c(paste0(r"{\frac{1}{}", mu, "^2}"), paste0(r"{\frac{1}{\sqrt{}", eta, "}}")),
    NULL)
  if (is.null(expressions)) return(NULL)
  c(link = paste0(expressions[1L], "=", eta), response = paste0(mu, "=", expressions[2L]))
}

.glmEquationTable <- function(jaspResults, dataset, options, ready, position) {
  if (!ready || !isTRUE(options[["equationTable"]]) ||
      !is.null(jaspResults[["equationTable"]]))
    return()

  equationTable <- createJaspTable(gettext("Systematic Component"))
  equationTable$dependOn(optionsFromObject = jaspResults[["modelSummary"]],
                         options = "equationTable")
  equationTable$position <- position
  equationTable$showSpecifiedColumnsOnly <- TRUE
  equationTable$addColumnInfo(name = "component", title = gettext("Component"), type = "string")
  equationTable$addColumnInfo(name = "equation", title = gettext("Equation"), type = "string")
  jaspResults[["equationTable"]] <- equationTable

  fit <- .glmComputeModel(jaspResults, dataset, options)[["fullModel"]]
  beta <- coef(fit)
  designNames <- colnames(model.matrix(fit))
  if (!identical(names(beta), designNames) && length(beta) > 0L) {
    if (!all(names(beta) %in% designNames)) {
      equationTable$setError(gettext("The model coefficients could not be matched to the design matrix."))
      return()
    }
    designNames <- names(beta)
  }

  # Aliased coefficients are undefined; report an equivalent predictor on
  # the observed design using the estimable coefficients only.
  aliased <- is.na(beta)
  if (any(aliased)) {
    equationTable$addFootnote(gettextf(
      "Aliased coefficients omitted: %s. New predictions require estimability.",
      paste(designNames[aliased], collapse = ", ")))
    beta <- beta[!aliased]
    designNames <- designNames[!aliased]
  }
  if (any(!is.finite(beta))) {
    equationTable$setError(gettext("Some model coefficients are not finite."))
    return()
  }

  designNames[designNames == "(Intercept)"] <- "1"
  designNames <- vapply(designNames, jaspBase::gsubInteractionSymbol, character(1))
  predictor <- if (length(beta)) r"{\hat{\beta}^{\top}X_i}" else "0"
  hasOffset <- !is.null(fit$offset)
  if (hasOffset)
    predictor <- paste0(predictor, " + o_i")

  equations <- .glmLinkEquations(family(fit)$link, eta = predictor)
  if (is.null(equations)) {
    equationTable$setError(gettext("The selected link function is not supported by the equation table."))
    return()
  }

  # The identity link needs only one equation for both scales.
  components <- c(gettext("Predictor vector"), gettext("Coefficients"),
                  gettext("Link scale"), gettext("Response scale"))
  # Keep column vectors narrow. For large models, use indexed design
  # entries and show their decoded names as ordinary text below the equations.
  # This keeps arbitrary user labels out of long LaTeX expressions.
  vectorTex <- function(entries) {
    paste0(r"{\begin{pmatrix}}", paste(entries, collapse = r"{\\}"), r"{\end{pmatrix}}")
  }
  decodedNames <- jaspBase::decodeColNames(designNames)
  useDesignKey <- length(beta) > 4L || any(nchar(decodedNames) > 35L)
  designTex <- if (useDesignKey) paste0("x_{i,", seq_along(beta), "}") else .glmMathText(decodedNames)
  designTex[designNames == "1"] <- "1"
  values <- c(paste0("X_i=", vectorTex(designTex)),
              paste0(r"{\hat{\beta}=}", vectorTex(.glmMathNumber(beta))),
              equations[["link"]], equations[["response"]])
  if (family(fit)$link == "identity") {
    components[3] <- gettext("Link and response scales")
    components <- components[-4]
    values <- values[-4]
  }
  if (!length(beta)) {
    components <- components[-c(1, 2)]
    values <- values[-c(1, 2)]
  }
  rows <- data.frame(component = components,
                     equation = vapply(values, .glmMath, character(1)),
                     stringsAsFactors = FALSE)
  if (useDesignKey && length(beta)) {
    key <- which(designNames != "1")
    if (length(key)) {
      keyRows <- data.frame(
        component = vapply(key, function(j) .glmMath(paste0("x_{i,", j, "}")), character(1)),
        equation = decodedNames[key],
        stringsAsFactors = FALSE)
      rows <- rbind(rows, keyRows)
    }
  }
  equationTable$setData(rows)
  equationTable$addFootnote(paste(gettext("Predictor and coefficient vectors use the same order."),
                                  .glmEquationPrecisionNote()))

  if (hasOffset)
    equationTable$addFootnote(gettextf("Offset: %s (fixed unit coefficient).", options[["offset"]]))
  if (family(fit)$link == "sqrt")
    equationTable$addFootnote(gettext("The square-root link requires non-negative linear predictors."))
  if (!isTRUE(fit$converged))
    equationTable$addFootnote(gettext("Model convergence failed."))

  # Document the factor coding stored in the fitted model, rather than
  # assuming that every factor is dummy coded.
  for (factorName in names(fit$contrasts)) {
    coding <- fit$contrasts[[factorName]]
    lev <- fit$xlevels[[factorName]]
    if (is.character(coding)) {
      equationTable$addFootnote(gettextf("Factor '%1$s': contrast coding %2$s; levels in order: %3$s.",
                                         factorName, paste(coding, collapse = ", "), paste(lev, collapse = ", ")))
    } else if (is.matrix(coding)) {
      codingLevels <- rownames(coding)
      if (is.null(codingLevels)) codingLevels <- lev
      if (is.null(codingLevels)) codingLevels <- seq_len(nrow(coding))
      codingRows <- vapply(seq_len(nrow(coding)), function(i)
        paste0(codingLevels[i], ": ", paste(.glmEquationNumber(coding[i, ]), collapse = ", ")), character(1))
      equationTable$addFootnote(gettextf("Factor '%1$s': contrast rows by level: %2$s.",
                                         factorName, paste(codingRows, collapse = "; ")))
    }
  }

  if (options[["family"]] == "bernoulli")
    equationTable$addFootnote(gettextf("%1$s level '%2$s' coded as class 1.",
                                       options[["dependent"]], levels(dataset[[options[["dependent"]]]])[2]))
  if (options[["family"]] == "binomial")
    equationTable$addFootnote(gettext("The conditional mean is the success probability."))
}

# Display the fitted CDF and conditional percentile formulas.
# For discrete responses, the usual percentile includes the full mass at
# the observed score; the mid-percentile includes half of that mass.
.glmConditionalPercentileRows <- function(familyName, phi, precisionWeighted) {
  discrete <- familyName %in% c("bernoulli", "binomial", "poisson")
  grouped <- familyName == "binomial"

  # d is the fitted dispersion at the observation's prior weight.
  # For continuous distributions, a positive finite dispersion is required.
  if (!discrete && (length(phi) != 1L || !is.finite(phi) || phi <= 0))
    return(data.frame(component = gettext("Percentile"),
                      equation = gettext("Not available: a positive finite dispersion estimate is required."),
                      stringsAsFactors = FALSE))

  d <- if (precisionWeighted) paste0(r"{\frac{}", .glmMathNumber(phi), "}{w_i}") else if (!discrete) .glmMathNumber(phi) else "1"
  expression <- switch(familyName,
    gaussian = paste0(r"{\Phi\left(\frac{y_i-\hat{\mu}_i}{\sqrt{}", d, r"{}}\right)}"),
    bernoulli = r"{\begin{cases}1-\hat{\mu}_i & y_i=0\\1 & y_i=1\end{cases}}",
    binomial = r"{\sum_{j=0}^{k_i}\binom{n_i}{j}\hat{\mu}_i^j(1-\hat{\mu}_i)^{n_i-j}}",
    poisson = r"{\sum_{j=0}^{y_i}\frac{e^{-\hat{\mu}_i}\hat{\mu}_i^j}{j!}}",
    gamma = r"{P\left(\frac{1}{d_i},\frac{y_i}{d_i\hat{\mu}_i}\right)}",
    inverseGaussian = r"{\begin{aligned}&\Phi\left(\sqrt{\frac{1}{d_i y_i}}\left(\frac{y_i}{\hat{\mu}_i}-1\right)\right)\\&+e^{2/(d_i\hat{\mu}_i)}\Phi\left(-\sqrt{\frac{1}{d_i y_i}}\left(\frac{y_i}{\hat{\mu}_i}+1\right)\right)\end{aligned}}")
  argumentTex <- if (grouped) "k_i" else "y_i"
  cdfTex <- paste0(r"{\hat{F}_i(}", argumentTex, ")")

  components <- c(gettext("Conditional CDF"),
                  gettext("Percentile"))
  equations <- c(.glmMath(paste0(r"{\displaystyle }", cdfTex, "=", expression)),
                 .glmMath(paste0(r"{C_i=100\,}", cdfTex)))

  if (discrete) {
    components <- c(components, gettext("Mid-percentile"))
    equations <- c(equations,
                   .glmMath(paste0(r"{C_i^{\mathrm{mid}}=100\left[\hat{F}_i(}", argumentTex, r"{-1)+\tfrac12\hat{P}_i(}",
                                   if (grouped) "K_i" else "Y_i", "=", argumentTex, r"{)\right]}")))
  }
  data.frame(component = components, equation = equations, stringsAsFactors = FALSE)
}

# Shared settings for the random component and percentile tables.
.glmDistributionSettings <- function(fit, options) {
  familyName <- options[["family"]]
  discrete <- familyName %in% c("bernoulli", "binomial", "poisson")
  hasWeights <- isTRUE(nzchar(options[["weights"]]))
  list(familyName = familyName, discrete = discrete,
       phi = if (discrete) 1 else summary(fit)$dispersion,
       grouped = familyName == "binomial", hasWeights = hasWeights,
       weightedDiscrete = hasWeights && familyName %in% c("bernoulli", "poisson"),
       precisionWeighted = hasWeights && !discrete)
}

.glmDistributionTable <- function(jaspResults, dataset, options, ready, position) {
  if (!ready || !isTRUE(options[["distributionTable"]]) ||
      !is.null(jaspResults[["distributionTable"]]))
    return()

  tab <- createJaspTable(gettext("Random Component"))
  tab$dependOn(optionsFromObject = jaspResults[["modelSummary"]],
               options = "distributionTable")
  tab$position <- position
  tab$showSpecifiedColumnsOnly <- TRUE
  tab$addColumnInfo(name = "component", title = gettext("Component"), type = "string")
  tab$addColumnInfo(name = "equation", title = gettext("Equation"), type = "string")
  jaspResults[["distributionTable"]] <- tab

  fit <- .glmComputeModel(jaspResults, dataset, options)[["fullModel"]]
  settings <- .glmDistributionSettings(fit, options)
  fam <- settings$familyName
  phi <- settings$phi
  validPhi <- length(phi) == 1L && is.finite(phi) && phi >= 0
  phiText <- if (validPhi) .glmMathNumber(phi) else r"{\hat{\phi}}"
  dispersion <- if (settings$precisionWeighted) r"{\frac{\phi}{w_i}}" else r"{\phi}"
  shape <- if (settings$precisionWeighted) r"{\frac{w_i}{\phi}}" else r"{\frac{1}{\phi}}"
  law <- switch(fam,
    gaussian = paste0(r"{\mathcal{N}\left(\mu_i,}", dispersion, r"{\right)}"),
    bernoulli = r"{\operatorname{Bernoulli}(\mu_i)}",
    binomial = r"{\operatorname{Binomial}(n_i,\mu_i)}",
    poisson = r"{\operatorname{Poisson}(\mu_i)}",
    gamma = paste0(r"{\operatorname{Gamma}\left(}", shape, ",", dispersion, r"{\mu_i\right)}"),
    inverseGaussian = paste0(r"{\operatorname{IG}\left(\mu_i,}", shape, r"{\right)}"))
  if (is.null(law)) {
    tab$setError(gettext("The selected family is not supported."))
    return()
  }
  conditioning <- if (settings$grouped) "X_i,n_i" else if (settings$precisionWeighted) "X_i,w_i" else "X_i"
  distribution <- if (settings$grouped)
    paste0(r"{K_i\mid }", conditioning, r"{\sim }", law, r"{;\quad Y_i=\frac{K_i}{n_i}}")
  else paste0(r"{Y_i\mid }", conditioning, r"{\sim }", law)

  variance <- switch(fam,
    gaussian = phiText,
    bernoulli = r"{\hat{\mu}_i(1-\hat{\mu}_i)}",
    binomial = r"{\frac{\hat{\mu}_i(1-\hat{\mu}_i)}{n_i}}",
    poisson = r"{\hat{\mu}_i}",
    gamma = paste0(phiText, r"{\,\hat{\mu}_i^2}"),
    inverseGaussian = paste0(phiText, r"{\,\hat{\mu}_i^3}"))
  if (settings$precisionWeighted)
    variance <- paste0(r"{\frac{}", variance, "}{w_i}")
  components <- c(gettext("Distribution"), gettext("Conditional variance"))
  equations <- c(.glmMath(distribution), .glmMath(paste0(r"{\widehat{\operatorname{Var}}(Y_i\mid }", conditioning, ")=", variance)))
  if (fam == "gaussian") {
    sdText <- if (validPhi) .glmMathNumber(sqrt(phi)) else r"{\sqrt{\hat{\phi}}}"
    if (settings$precisionWeighted)
      sdText <- paste0(r"{\frac{}", sdText, r"{}{\sqrt{w_i}}}")
    components <- c(components, gettext("Conditional SD"))
    equations <- c(equations, .glmMath(paste0(r"{\hat{\sigma}_i=}", sdText)))
  }
  if (fam %in% c("gamma", "inverseGaussian")) {
    components <- append(components, gettext("Dispersion"), after = 1L)
    equations <- append(equations, if (validPhi) .glmMath(paste0(r"{\hat{\phi}=}", phiText)) else gettext("Not available"), after = 1L)
  }
  if (settings$weightedDiscrete) {
    components <- c(components, gettext("Working variance"))
    equations <- c(equations, .glmMath(paste0(r"{\frac{}", variance, "}{w_i}")))
  }
  tab$setData(data.frame(component = components, equation = equations, stringsAsFactors = FALSE))

  if (fam == "gamma")
    tab$addFootnote(gettext("Gamma parameters: shape, scale."))
  if (fam == "inverseGaussian")
    tab$addFootnote(gettext("IG parameters: mean, shape."))

  if (!settings$discrete)
    tab$addFootnote(paste(if (fam == "gaussian") gettext("Dispersion is the estimated unit-weight variance.") else gettext("Pearson dispersion estimate."), .glmEquationPrecisionNote()))
  if (!settings$discrete && (!validPhi || phi == 0))
    tab$addFootnote(gettext("A positive finite dispersion is required."))
  if (settings$grouped)
    tab$addFootnote(gettextf("Trials: %s. The response is a proportion.", options[["weights"]]))
  if (settings$hasWeights && !settings$grouped)
    tab$addFootnote(gettextf("Prior weights: %s.", options[["weights"]]))
  if (settings$precisionWeighted)
    tab$addFootnote(gettext("Assumes relative-precision weights."))
  if (settings$weightedDiscrete)
    tab$addFootnote(gettext("Unit-response distribution; working variance uses prior weights."))
  if (fam == "bernoulli")
    tab$addFootnote(gettextf("%1$s level '%2$s' coded as class 1.", options[["dependent"]], levels(dataset[[options[["dependent"]]]])[2]))
  if (!is.null(fit$offset))
    tab$addFootnote(gettext("Conditional on the offset."))
  if (!isTRUE(fit$converged))
    tab$addFootnote(gettext("The fitting algorithm did not converge."))
}

.glmPercentileTable <- function(jaspResults, dataset, options, ready, position) {
  if (!ready || !isTRUE(options[["percentileTable"]]) ||
      !is.null(jaspResults[["percentileTable"]]))
    return()

  tab <- createJaspTable(gettext("Conditional Percentiles"))
  tab$dependOn(optionsFromObject = jaspResults[["modelSummary"]],
               options = "percentileTable")
  tab$position <- position
  tab$showSpecifiedColumnsOnly <- TRUE
  tab$addColumnInfo(name = "component", title = gettext("Component"), type = "string")
  tab$addColumnInfo(name = "equation", title = gettext("Equation"), type = "string")
  jaspResults[["percentileTable"]] <- tab

  fit <- .glmComputeModel(jaspResults, dataset, options)[["fullModel"]]
  settings <- .glmDistributionSettings(fit, options)
  fam <- settings$familyName
  phi <- settings$phi
  rows <- .glmConditionalPercentileRows(fam, phi, settings$precisionWeighted)
  if (!settings$discrete && length(phi) == 1L && is.finite(phi) && phi > 0) {
    phiText <- .glmMathNumber(phi)
    d <- if (settings$precisionWeighted) paste0(r"{\frac{}", phiText, "}{w_i}") else phiText
    if (fam != "gaussian") {
      # Keep the longer Gamma and inverse-Gaussian CDFs readable.
      rows <- rbind(data.frame(component = gettext("Dispersion for CDF"), equation = .glmMath(paste0("d_i=", d)), stringsAsFactors = FALSE), rows)
    }
  }
  tab$setData(rows)
  responseNote <- if (settings$grouped)
    gettext("Use the observed success count and fitted success probability.")
  else gettext("Use the observed score and fitted mean.")
  if (settings$precisionWeighted)
    responseNote <- paste(responseNote, gettext("Include the prior weight."))
  tab$addFootnote(paste(responseNote, gettext("Percentiles use fitted parameters.")))
  if (settings$discrete)
    tab$addFootnote(gettext("Mid-percentiles include half the mass at the observed score."))
  if (settings$grouped)
    tab$addFootnote(gettextf("Trials: %s.", options[["weights"]]))
  if (!settings$discrete)
    tab$addFootnote(.glmEquationPrecisionNote())
  if (fam %in% c("gaussian", "inverseGaussian"))
    tab$addFootnote(gettext("The normal CDF is standardised."))
  if (fam == "gamma")
    tab$addFootnote(gettext("Gamma CDF: regularised lower incomplete gamma function; zero at non-positive scores."))
  if (fam == "inverseGaussian")
    tab$addFootnote(gettext("Zero CDF at non-positive scores. Numerical evaluation: statmod."))
  if (settings$precisionWeighted)
    tab$addFootnote(gettext("Percentiles assume relative-precision weights."))
  if (settings$weightedDiscrete)
    tab$addFootnote(gettext("Percentiles refer to a single unit-level response."))
  if (fam == "bernoulli")
    tab$addFootnote(gettextf("%1$s level '%2$s' coded as class 1.", options[["dependent"]], levels(dataset[[options[["dependent"]]]])[2]))
  if (!isTRUE(fit$converged))
    tab$addFootnote(gettext("The fitting algorithm did not converge."))
}


# Export formulas using the fitted design matrix, rather than the rounded display.
.glmExportNumber <- function(x, decimal = ".", digits = 17L) {
  trimws(formatC(x, digits = digits, format = "g", decimal.mark = decimal))
}

# Convert a one-based column number to a spreadsheet cell in row 2.
.glmExportCell <- function(i) {
  label <- ""
  while (i > 0L) {
    i <- i - 1L
    label <- paste0(LETTERS[i %% 26L + 1L], label)
    i <- i %/% 26L
  }
  paste0(label, "2")
}

# Use the same fitted parameters for all export formats. The caller must supply
# numeric design-matrix columns (contrast codes and interaction products).
.glmExportFormulas <- function(beta, designNames, link, familyName, phi = 1,
                               precisionWeighted = FALSE, hasOffset = FALSE,
                               format = "r", gamma = NULL, dispersionNames = NULL) {
  if (length(beta) != length(designNames) || any(!is.finite(beta)))
    stop("Non-finite or unmatched coefficients.")
  discrete <- familyName %in% c("bernoulli", "binomial", "poisson")
  variableDispersion <- !is.null(gamma)
  if (variableDispersion && (discrete || !length(gamma) || length(gamma) != length(dispersionNames) || any(!is.finite(gamma))))
    stop(gettext("Invalid dispersion coefficients."))
  if (!discrete && !variableDispersion && (length(phi) != 1L || !is.finite(phi) || phi <= 0))
    stop("A positive finite dispersion is required.")
  isR <- identical(format, "r")
  french <- identical(format, "excelFr")
  comma <- format %in% c("excelFr", "calcComma")
  sep <- if (identical(format, "excel")) "," else ";"
  num <- function(x) .glmExportNumber(x, if (comma) "," else ".", if (isR) 17L else 15L)
  aliases <- c(IF = "SI", AND = "ET", COUNT = "NB", INT = "ENT", SQRT = "RACINE",
               "NORM.DIST" = "LOI.NORMALE.N", "NORM.S.DIST" = "LOI.NORMALE.STANDARD.N",
               "BINOM.DIST" = "LOI.BINOMIALE.N", "POISSON.DIST" = "LOI.POISSON.N",
               "GAMMA.DIST" = "LOI.GAMMA.N")
  call <- function(name, ...) {
    if (french && name %in% names(aliases)) name <- unname(aliases[name])
    paste0(name, "(", paste(c(...), collapse = sep), ")")
  }
  rows <- data.frame(component = character(), location = character(), formula = character(), stringsAsFactors = FALSE)
  add <- function(label, location, formula = "") {
    rows <<- rbind(rows, data.frame(component = label, location = location,
                                   formula = formula, stringsAsFactors = FALSE))
    location
  }
  input <- function(label, variable) {
    if (isR) add(label, variable, paste0(variable, " <- NA_real_"))
    else add(label, .glmExportCell(nrow(rows) + 1L), gettext("Enter value"))
  }
  output <- function(label, variable, expression) {
    if (isR) add(label, variable, paste0(variable, " <- ", expression))
    else add(label, .glmExportCell(nrow(rows) + 1L), paste0("=", expression))
  }
  y <- input(if (familyName == "binomial") gettext("Observed success count") else gettext("Observed score"), "y")
  terms <- character(length(beta))
  for (j in seq_along(beta)) {
    coefficient <- paste0("(", num(beta[j]), ")")
    if (designNames[j] == "(Intercept)") terms[j] <- coefficient
    else {
      x <- input(designNames[j], paste0("x", j))
      terms[j] <- paste0(coefficient, "*", x)
    }
  }
  if (hasOffset) terms <- c(terms, input(gettext("Offset (link scale)"), "offset"))
  dispTerms <- character(length(gamma))
  if (variableDispersion) for (j in seq_along(gamma)) {
    coefficient <- paste0("(", num(gamma[j]), ")")
    if (dispersionNames[j] == "(Intercept)") dispTerms[j] <- coefficient
    else {
      z <- input(paste0(gettext("Dispersion"), ": ", dispersionNames[j]), paste0("z", j))
      dispTerms[j] <- paste0(coefficient, "*", z)
    }
  }
  n <- if (familyName == "binomial") input(gettext("Number of trials"), "n") else "1"
  w <- if (precisionWeighted) input(gettext("Positive precision weight"), "w") else "1"
  inputs <- rows$location
  etaExpr <- if (length(terms)) paste(terms, collapse = "+") else "0"

  # Refuse missing/non-numeric inputs instead of silently treating blank cells as 0.
  conditions <- if (isR) paste0("all(is.finite(c(", paste(inputs, collapse = ", "), ")))") else
    paste0(call("COUNT", paste0(inputs[1L], ":", tail(inputs, 1L))), "=", length(inputs))
  if (discrete) {
    conditions <- c(conditions, paste0(y, ">=0"),
                    if (isR) paste0(y, "==floor(", y, ")") else paste0(y, "=", call("INT", y)))
    if (familyName %in% c("bernoulli", "binomial")) conditions <- c(conditions, paste0(y, "<=", n))
  }
  if (familyName == "binomial") conditions <- c(conditions, paste0(n, ">0"),
    if (isR) paste0(n, "==floor(", n, ")") else paste0(n, "=", call("INT", n)))
  if (precisionWeighted) conditions <- c(conditions, paste0(w, ">0"))
  if (familyName %in% c("gamma", "inverseGaussian")) conditions <- c(conditions, paste0(y, ">0"))
  if (isR) {
    # Put checks in the executable code, without adding spreadsheet columns.
    add(gettext("Check inputs"), "", paste0("stopifnot(", paste(conditions, collapse = ", "), ")"))
    eta <- output(gettext("Linear predictor"), "eta", etaExpr)
    inverseLink <- paste0("stats::make.link(", encodeString(link, quote = '"'), ")$linkinv(eta)")
    if (link == "sqrt") inverseLink <- paste0("if (eta >= 0) ", inverseLink, " else NA_real_")
    mu <- output(gettext("Conditional mean"), "mu", inverseLink)
  } else {
    eta <- output(gettext("Linear predictor"), "eta", call("IF", call("AND", conditions), etaExpr, "NA()"))
    # Stable logistic formula; avoid squaring the negative branch of sqrt.
    expr <- switch(link,
      identity = eta,
      log = call("EXP", eta),
      logit = call("IF", paste0(eta, ">=0"), paste0("1/(1+", call("EXP", paste0("-", eta)), ")"),
                   paste0(call("EXP", eta), "/(1+", call("EXP", eta), ")")),
      probit = call("NORM.S.DIST", eta, "1"),
      cauchit = paste0(num(0.5), "+", call("ATAN", eta), "/PI()"),
      cloglog = call("IF", paste0(eta, ">6"), "1",
                     call("IF", paste0(eta, "<-18"), call("EXP", eta),
                          paste0("1-", call("EXP", paste0("-", call("EXP", eta)))))),
      inverse = paste0("1/", eta),
      sqrt = paste0(eta, "^2"),
      "1/mu^2" = paste0("1/", call("SQRT", eta)),
      stop("Unsupported link."))
    if (link == "sqrt") expr <- call("IF", paste0(eta, ">=0"), expr, "NA()")
    mu <- output(gettext("Conditional mean"), "mu", expr)
  }
  phiExpr <- if (variableDispersion) {
    delta <- output(gettext("Log dispersion"), "log_phi", paste(dispTerms, collapse = "+"))
    output(gettext("Conditional dispersion"), "phi", if (isR) paste0("exp(", delta, ")") else call("EXP", delta))
  } else num(phi)
  d <- if (precisionWeighted) paste0("(", phiExpr, "/", w, ")") else phiExpr
  # A distribution must have valid parameters for the new observation.
  validMu <- switch(familyName,
    gaussian = character(),
    bernoulli = , binomial = c(paste0(mu, ">=0"), paste0(mu, "<=1")),
    poisson = paste0(mu, ">=0"),
    gamma = , inverseGaussian = paste0(mu, ">0"),
    stop("Unsupported family."))
  if (variableDispersion) validMu <- c(validMu, paste0(phiExpr, ">0"))
  if (isR) {
    valid <- c("is.finite(mu)", validMu, if (variableDispersion) "is.finite(phi)")
    cdf <- switch(familyName,
      gaussian = paste0("pnorm(y, mu, sqrt(", d, "))"),
      bernoulli = "pbinom(y, 1, mu)", binomial = "pbinom(y, n, mu)",
      poisson = "ppois(y, mu)", gamma = paste0("pgamma(y, shape = 1/", d, ", scale = ", d, "*mu)"),
      inverseGaussian = paste0("statmod::pinvgauss(y, mean = mu, dispersion = ", d, ")"))
    output(gettext("Conditional percentile"), "percentile", paste0("if (", paste(valid, collapse = " && "), ") 100 * ", cdf, " else NA_real_"))
    if (discrete) {
      mass <- switch(familyName, bernoulli = "dbinom(y, 1, mu)", binomial = "dbinom(y, n, mu)", poisson = "dpois(y, mu)")
      output(gettext("Conditional mid-percentile"), "mid_percentile", paste0("max(0, min(100, percentile - 50 * ", mass, "))"))
    }
    add(gettext("Results"), "", if (discrete) "c(percentile = percentile, mid_percentile = mid_percentile)" else "percentile")
  } else {
    guard <- function(expr) if (length(validMu)) call("IF", call("AND", validMu), expr, "NA()") else expr
    cdf <- switch(familyName,
      gaussian = call("NORM.DIST", y, mu, call("SQRT", d), "1"),
      bernoulli = , binomial = call("BINOM.DIST", y, n, mu, "1"),
      poisson = call("POISSON.DIST", y, mu, "1"),
      gamma = call("IF", paste0(y, "<=0"), "0", call("GAMMA.DIST", y, paste0("1/", d), paste0(d, "*", mu), "1")),
      inverseGaussian = {
        # For b >= 8, evaluate the scaled normal tail using a 12-term
        # continued fraction for the Mills ratio, avoiding exp overflow.
        a <- output(gettext("Inverse Gaussian: a"), "a", guard(call("IF", paste0(y, "<=0"), "0",
              paste0("(", y, "/", mu, "-1)/", call("SQRT", paste0(d, "*", y))))))
        b <- output(gettext("Inverse Gaussian: b"), "b", guard(call("IF", paste0(y, "<=0"), "0",
              paste0("(", y, "/", mu, "+1)/", call("SQRT", paste0(d, "*", y))))))
        frac <- b
        for (j in 12:1) frac <- paste0(b, "+", j, "/(", frac, ")")
        mills <- paste0("1/(", frac, ")")
        scaled <- paste0(call("EXP", paste0("-(", a, "^2)/2")), "/", call("SQRT", "2*PI()"), "*", mills)
        ordinary <- call("EXP", paste0("2/(", d, "*", mu, ")+", call("LN", call("NORM.S.DIST", paste0("-", b), "1"))))
        tail <- call("IF", paste0(b, ">=8"), scaled, ordinary)
        call("IF", paste0(y, "<=0"), "0", call("MIN", "1", call("MAX", "0", paste0(call("NORM.S.DIST", a, "1"), "+", tail))))
      })
    percentile <- output(gettext("Conditional percentile"), "percentile", guard(paste0("100*", cdf)))
    if (discrete) {
      mass <- if (familyName == "poisson") call("POISSON.DIST", y, mu, "0") else call("BINOM.DIST", y, n, mu, "0")
      output(gettext("Conditional mid-percentile"), "mid_percentile", guard(call("MIN", "100", call("MAX", "0", paste0(percentile, "-50*", mass)))))
    }
  }
  rows
}

.glmFormulaExportTable <- function(jaspResults, dataset, options, ready, position, dispersion = NULL) {
  if (!ready || !isTRUE(options[["formulaExport"]]) || !is.null(jaspResults[["formulaExport"]])) return()
  format <- options[["formulaExportFormat"]]
  if (is.null(format)) format <- "r"
  titles <- c(r = "R", calc = gettext("LibreOffice Calc (decimal point)"),
              calcComma = gettext("LibreOffice Calc (decimal comma)"),
              excel = gettext("Excel (English)"), excelFr = gettext("Excel (French)"))
  if (!format %in% names(titles)) format <- "r"
  variable <- identical(.glmOption(options, "formulaExportModel", "classical"), "variable")
  tab <- createJaspTable(gettextf("Executable Formulas — %s", titles[[format]]))
  tab$dependOn(optionsFromObject = jaspResults[["modelSummary"]], options = c("formulaExport", "formulaExportFormat", "formulaExportModel", "glmVariableDispersion", "glmDispersionPredictors", "glmExportIndividualCI", "glmNormStandard", "glmStandardMean", "glmStandardSD", .glmIndividualCIOptions()))
  tab$position <- position
  tab$showSpecifiedColumnsOnly <- TRUE
  tab$addColumnInfo(name = "component", title = gettext("Component"), type = "string")
  tab$addColumnInfo(name = "location", title = if (format == "r") gettext("Variable") else gettext("Cell"), type = "string")
  tab$addColumnInfo(name = "formula", title = gettext("Code or formula"), type = "string")
  jaspResults[["formulaExport"]] <- tab
  fit <- .glmComputeModel(jaspResults, dataset, options)[["fullModel"]]
  settings <- .glmDistributionSettings(fit, options)
  if (settings$weightedDiscrete && any(fit$prior.weights != 1)) {
    tab$setError(gettext("Export requires unit weights for Poisson or Bernoulli data.")); return()
  }
  if (variable && (!isTRUE(options[["glmVariableDispersion"]]) || is.null(dispersion) || !is.null(dispersion$error))) {
    tab$setError(gettext("Fit a variable dispersion model before exporting its formulas.")); return()
  }
  beta <- if (variable) dispersion$beta else coef(fit)
  design <- colnames(model.matrix(fit))
  if (!isTRUE(fit$converged) || any(!is.finite(beta)) || !identical(names(beta), design)) {
    tab$setError(gettext("Formula export requires a converged model with finite, non-aliased coefficients matching the design matrix."))
    return()
  }
  labels <- jaspBase::decodeColNames(vapply(design, jaspBase::gsubInteractionSymbol, character(1)))
  labels[design == "(Intercept)"] <- "(Intercept)"
  if (any(design != "(Intercept)" & labels == "(Intercept)")) {
    tab$setError(gettext("Ambiguous predictor name."))
    return()
  }
  if (!variable && !settings$discrete && (length(settings$phi) != 1L || !is.finite(settings$phi) || settings$phi <= 0)) {
    tab$setError(gettext("A positive finite dispersion is required for formula export."))
    return()
  }
  zlabels <- if (variable) jaspBase::decodeColNames(names(dispersion$gamma)) else NULL
  if (variable) zlabels[names(dispersion$gamma) == "(Intercept)"] <- "(Intercept)"
  rows <- tryCatch(.glmExportFormulas(beta, labels, family(fit)$link, settings$familyName, settings$phi,
                             settings$precisionWeighted, !is.null(fit$offset), format,
                             gamma = if (variable) dispersion$gamma else NULL, dispersionNames = zlabels), error = function(e) e)
  if (inherits(rows, "error")) { tab$setError(conditionMessage(rows)); return() }
  if (isTRUE(options[["glmExportIndividualCI"]])) {
    rows <- tryCatch({
      dm <- if (variable) dispersion else NULL
      spec <- .glmParametricSpec(fit, settings$familyName, dm)
      .glmAppendDeltaExport(rows, spec, labels, family(fit)$link, settings$familyName,
        settings$precisionWeighted, !is.null(fit$offset), format, zlabels,
        .glmOption(options, "glmIndividualCILevel", .95))
    }, error = function(e) e)
    if (inherits(rows, "error")) { tab$setError(conditionMessage(rows)); return() }
    tab$addFootnote(gettext("Model-based delta CI. Extreme probabilities may yield undefined limits."))
  }
  rows <- tryCatch(.glmAppendScoreExport(rows, settings$familyName, format,
    scale = if (isTRUE(.glmOption(options, "glmNormStandard", TRUE))) .glmScoreScale(options) else FALSE), error = function(e) e)
  if (inherits(rows, "error")) { tab$setError(conditionMessage(rows)); return() }
  tab$setData(rows)
  tab$addFootnote(if (variable) gettext("Joint maximum likelihood: mean and log dispersion.") else gettext("Classical GLM."))
  if (variable) {
    tab$addFootnote(gettext("Enter separate mean and dispersion design values; repeat shared predictors."))
    # Capture actual dispersion contrast codes, including variables absent from the mean design.
    data <- .glmAlignedData(fit, dataset)
    z <- .glmDispersionDesign(data, dispersion$vars, dispersion$contrasts)
    for (v in dispersion$vars) if (is.factor(data[[v]])) {
      lev <- levels(data[[v]])
      coding <- attr(z, "contrasts")[[v]]
      if (is.character(coding)) coding <- tryCatch({
        f <- factor(lev, levels = lev, ordered = is.ordered(data[[v]])); contrasts(f) <- coding; contrasts(f)
      }, error = function(e) NULL)
      if (is.matrix(coding)) {
        lev <- if (is.null(rownames(coding))) lev else rownames(coding)
        codes <- vapply(seq_len(nrow(coding)), function(i) paste0(lev[i], ": ", paste(.glmExportNumber(coding[i, ]), collapse = ", ")), character(1))
        tab$addFootnote(gettextf("Dispersion contrasts for %1$s: %2$s.", jaspBase::decodeColNames(v), paste(codes, collapse = "; ")))
      }
    }
  }
  if (format == "r") {
    tab$addFootnote(gettext("Copy rows into R; replace missing inputs with one observation."))
    tab$addFootnote(gettext("Fitted estimates are exported with 17 significant digits."))
  } else {
    tab$addFootnote(gettext("Enter inputs and formulas in the indicated cells; fill down."))
    if (format %in% c("calc", "calcComma"))
      tab$addFootnote(gettext("Calc: English function names, semicolons and matching decimal format."))
    if (format == "excel") tab$addFootnote(gettext("Excel: English function names, decimal point and comma argument separator."))
    if (format == "excelFr") tab$addFootnote(gettext("Excel: French function names, decimal comma and semicolon argument separator."))
    if (settings$familyName == "inverseGaussian")
      tab$addFootnote(gettext("Inverse Gaussian: verify extreme tails against statmod in R."))
    tab$addFootnote(gettext("Spreadsheet estimates: 15 significant digits. Normal-equivalent scores at 0 or 100 are undefined in spreadsheets."))
  }
  tab$addFootnote(gettext("Enter design-matrix values, including contrasts and interactions. The intercept is included."))
  for (factorName in names(fit$contrasts)) {
    coding <- fit$contrasts[[factorName]]
    lev <- fit$xlevels[[factorName]]
    if (is.character(coding)) {
      # Reconstruct the stored contrast matrix for ordinary factor coding.
      codingName <- coding
      coding <- tryCatch({
        f <- factor(lev, levels = lev)
        contrasts(f) <- codingName
        contrasts(f)
      }, error = function(e) NULL)
      if (is.null(coding)) {
        tab$addFootnote(gettextf("Factor '%1$s': contrast coding %2$s; levels in order: %3$s.", factorName, paste(codingName, collapse = ", "), paste(lev, collapse = ", ")))
        next
      }
    }
    if (is.matrix(coding)) {
      codingLevels <- rownames(coding)
      if (is.null(codingLevels)) codingLevels <- lev
      if (is.null(codingLevels)) codingLevels <- seq_len(nrow(coding))
      codingRows <- vapply(seq_len(nrow(coding)), function(i)
        paste0(codingLevels[i], " = (", paste(.glmExportNumber(coding[i, ]), collapse = ", "), ")"), character(1))
      tab$addFootnote(gettextf("Factor '%1$s': contrast codes by level: %2$s.", factorName, paste(codingRows, collapse = "; ")))
    }
  }
  if (settings$grouped) tab$addFootnote(gettext("Enter success count and total trials, rather than a proportion."))
  if (settings$precisionWeighted) tab$addFootnote(gettext("Assumes relative-precision weights."))
  if (settings$weightedDiscrete) tab$addFootnote(gettext("The discrete CDF refers to a single unit-level response."))
  if (settings$familyName == "bernoulli") tab$addFootnote(gettextf("%1$s level '%2$s' coded as class 1.", options[["dependent"]], levels(dataset[[options[["dependent"]]]])[2]))
  if (!is.null(fit$offset)) tab$addFootnote(gettextf("Offset input: '%s', on the link scale.", options[["offset"]]))
}


# Diagnostics container
.glmDiagnostics <- function(jaspResults, dataset, options, ready, position) {

  if (!ready) return()

  diagnosticsContainer <- createJaspContainer(title = gettext("Diagnostics"))
  diagnosticsContainer$position <- position
  jaspResults[["diagnosticsContainer"]] <- diagnosticsContainer

  .glmPlotResVsFitted(jaspResults, dataset, options, ready, position = 1)

  .glmPlotResVsPredictor(jaspResults, dataset, options, ready, residType = "deviance", position = 2)
  .glmPlotResVsPredictor(jaspResults, dataset, options, ready, residType = "Pearson", position = 3)
  .glmPlotResVsPredictor(jaspResults, dataset, options, ready, residType = "quantile", position = 4)

  qqOptions <- options
  qqOptions$devianceResidualQqPlot <- FALSE
  qqOptions$pearsonResidualQqPlot <- FALSE
  if (isTRUE(options$glmQQEnvelope)) qqOptions$quantileResidualQqPlot <- FALSE
  .glmPlotResQQ(jaspResults, dataset, qqOptions, ready, position = 5)

  .glmPlotResPartial(jaspResults, dataset, options, ready, position = 6)

  .glmPlotZVsEta(jaspResults, dataset, options, ready, position = 7)

  .glmOutlierTable(jaspResults, dataset, options, ready, position = 8, residType = "quantile")
  .glmOutlierTable(jaspResults, dataset, options, ready, position = 8, residType = "standardized deviance")
  .glmOutlierTable(jaspResults, dataset, options, ready, position = 8, residType = "studentized deviance")

  .glmInfluenceTable(jaspResults[["diagnosticsContainer"]],
                     jaspResults[["glmModels"]][["object"]][["fullModel"]],
                     dataset, options, ready, position = 9)

  .glmMulticolliTable(jaspResults, dataset, options, ready, position = 10)

  fit <- jaspResults[["glmModels"]][["object"]][["fullModel"]]
  .glmDispersionDiagnostics(jaspResults, fit, options, position = 11)
  .glmAssumptionPlots(jaspResults, fit, options, position = 12)
  .glmQQEnvelopeOutput(jaspResults, fit, options, position = 13)

  return()
}

# Diagnostics for the variance model. Prior weights are trial sizes for grouped
# binomial data and relative precision weights for continuous GLMs.
.glmDiagnosticData <- function(fit) {
  fam <- stats::family(fit)
  y <- fit$y
  mu <- stats::fitted(fit)
  x <- stats::model.matrix(fit)
  w <- fit$prior.weights
  if (is.null(w)) w <- rep(1, length(mu))
  offset <- fit$offset
  if (is.null(offset)) offset <- rep(0, length(mu))
  if (!is.numeric(y) || !is.null(dim(y)) || length(y) != length(mu) ||
      nrow(x) != length(mu) || length(w) != length(mu) || length(offset) != length(mu) ||
      any(!is.finite(w)) || any(w < 0))
    stop(gettext("The fitted response, design matrix or weights could not be recovered."))
  keep <- w > 0
  y <- y[keep]; mu <- mu[keep]; w <- w[keep]; x <- x[keep, , drop = FALSE]; offset <- offset[keep]
  if (!length(y) || any(!is.finite(c(y, mu, x, offset))))
    stop(gettext("The fitted model contains non-finite values."))
  list(y = y, mu = mu, x = x, w = w, offset = offset, family = fam,
       df = fit$df.residual, rank = fit$rank, intercept = attr(stats::terms(fit), "intercept") == 1L)
}

.glmPearsonSquares <- function(y, mu, w, family) {
  v <- family$variance(mu)
  if (any(!is.finite(v)) || any(v <= 0)) return(rep(NA_real_, length(y)))
  w * (y - mu)^2 / v
}

# Conservative rule for displaying the asymptotic saturated-model tests.
.glmChiSquareGofAvailable <- function(fit, familyName) {
  if (!familyName %in% c("poisson", "binomial") || !isTRUE(fit$converged)) return(FALSE)
  d <- tryCatch(.glmDiagnosticData(fit), error = function(e) NULL)
  if (is.null(d) || d$df <= 0) return(FALSE)
  if (familyName == "poisson") return(all(d$w == 1) && all(d$mu >= 5))
  all(d$w == round(d$w)) && all(d$w * d$mu >= 5) && all(d$w * (1 - d$mu) >= 5)
}

# Koenker-type auxiliary statistic: does the design explain squared Pearson
# residuals? Bootstrap calibration is used rather than an asymptotic chi-square
# approximation, including for non-Gaussian continuous GLMs.
.glmVarianceStructureStatistic <- function(squares, x) {
  if (any(!is.finite(squares)) || length(squares) != nrow(x)) return(NA_real_)
  z <- cbind(1, x)
  a <- stats::lm.fit(z, squares)
  tss <- sum((squares - mean(squares))^2)
  if (a$rank <= 1L || a$rank >= length(squares) || !is.finite(tss) || tss <= 0) return(NA_real_)
  length(squares) * max(0, min(1, 1 - sum(a$residuals^2) / tss))
}

.glmAssumptionPlots <- function(jaspResults, fit, options, position) {
  keys <- c("glmScaleLocation", "glmResidualOrder", "glmCookPlot")
  enabled <- vapply(keys, function(k) isTRUE(.glmOption(options, k, FALSE)), logical(1))
  if (!any(enabled)) return()
  box <- createJaspContainer(gettext("Additional Assumption Plots"))
  box$position <- position
  box$dependOn(optionsFromObject = jaspResults[["modelSummary"]], options = c(keys,"glmDependenceMaxLag"))
  jaspResults[["diagnosticsContainer"]][["assumptionPlots"]] <- box
  titles <- c(gettext("Scale-Location Plot"), gettext("Residuals in Observation Order"), gettext("Cook's Distance"))
  for (i in which(enabled)) {
    .glmCreatePlotPlaceholder(box, index = keys[i], title = titles[i])
    .glmInsertPlot(box[[keys[i]]], .glmFillAssumptionPlot, model = fit, plotType = keys[i])
  }
  if (isTRUE(.glmOption(options,"glmResidualOrder",FALSE))) {
    tab <- createJaspTable(gettext("Lagged Residual Dependence")); box[["laggedDependence"]] <- tab
    tryCatch({
      r <- stats::rstandard(fit,type="pearson")
      # Keep the included-row position. Missing/non-finite residuals cannot be silently re-ordered.
      if(any(!is.finite(r))) stop(gettext("Non-finite standardised Pearson residuals; lagged dependence is unavailable."))
      dep <- .plusLagCorrelation(r,rep("all",length(r)),seq_along(r),.glmOption(options,"glmDependenceMaxLag",10L))
      if(!nrow(dep$data)) stop(gettext("At least two included observations are needed."))
      .glmAddData(tab,dep$data,c(gettext("Lag"),gettext("Pairs"),gettext("Correlation")))
      tab$addFootnote(gettext("Only interpret lagged correlations when row order has a meaningful sequence. Lags count included observations, not elapsed time. Descriptive only; no independence test or calibrated confidence limits."))
      .glmCreatePlotPlaceholder(box,index="laggedDependencePlot",title=gettext("Lagged Residual Correlations"))
      .glmInsertPlot(box[["laggedDependencePlot"]],.plusDrawLagCorrelation,data=dep$data)
    },error=function(e) tab$setError(conditionMessage(e)))
  }
}

.glmFillAssumptionPlot <- function(model, plotType) {
  if (plotType == "glmCookPlot") {
    y <- stats::cooks.distance(model)
    d <- data.frame(x = seq_along(y), y = y)
    return(ggplot2::ggplot(d[is.finite(d$y), ], ggplot2::aes(x = x, y = y)) +
      ggplot2::geom_segment(ggplot2::aes(xend = x, yend = 0)) +
      ggplot2::labs(x = gettext("Included observation order"), y = gettext("Cook's distance")) + jaspGraphs::themeJaspRaw())
  }
  r <- stats::rstandard(model, type = "pearson")
  if (plotType == "glmResidualOrder") {
    d <- data.frame(x = seq_along(r), y = r)
    return(ggplot2::ggplot(d[is.finite(d$y), ], ggplot2::aes(x = x, y = y)) +
      ggplot2::geom_hline(yintercept = 0, linetype = "dashed") + ggplot2::geom_point() +
      ggplot2::labs(x = gettext("Included observation order"), y = gettext("Standardised Pearson residual")) + jaspGraphs::themeJaspRaw())
  }
  d <- data.frame(x = stats::fitted(model), y = sqrt(abs(r)))
  d <- d[is.finite(d$x) & is.finite(d$y), , drop = FALSE]
  p <- ggplot2::ggplot(d, ggplot2::aes(x = x, y = y)) + ggplot2::geom_point() +
    ggplot2::labs(x = gettext("Fitted value (response scale)"), y = gettext("Square root of absolute standardised Pearson residual")) + jaspGraphs::themeJaspRaw()
  if (nrow(d) >= 10 && length(unique(d$x)) >= 5) p <- p + ggplot2::geom_smooth(method = "loess", formula = y ~ x, se = FALSE)
  p
}

# Plots: Residuals vs. fitted
.glmPlotResVsFitted <- function(jaspResults, dataset, options, ready, position = 4) {

  plotNames <- c("devianceResidualVsFittedPlot", "pearsonResidualVsFittedPlot", "quantileResidualVsFittedPlot")
  if (!ready || !any(unlist(options[plotNames])))
    return()

  residNames <- c("deviance", "Pearson", "quantile")

  glmPlotResVsFittedContainer <- createJaspContainer(gettext("Residuals vs. Fitted Plots"))
  glmPlotResVsFittedContainer$dependOn(optionsFromObject = jaspResults[["modelSummary"]],
                                       options           = c(plotNames, "seed", "setSeed"))
  glmPlotResVsFittedContainer$position <- position
  jaspResults[["diagnosticsContainer"]][["glmPlotResVsFitted"]] <- glmPlotResVsFittedContainer


  if (!is.null(jaspResults[["glmModels"]])) {
    glmFullModel <- jaspResults[["glmModels"]][["object"]][["fullModel"]]
    for (i in 1:length(plotNames)) {
      if (options[[plotNames[[i]]]]) {
        .glmCreatePlotPlaceholder(glmPlotResVsFittedContainer,
                                  index = plotNames[[i]],
                                  title = gettextf("Standardized %1s residuals vs. fitted values", residNames[[i]]))

        .glmInsertPlot(glmPlotResVsFittedContainer[[plotNames[[i]]]],
                       .glmFillPlotResVsFitted,
                       residType = residNames[[i]],
                       model = glmFullModel,
                       family = options[["family"]],
                       options = options)
      }
    }
  }
  return()
}

.glmFillPlotResVsFitted <- function(residType, model, family, options) {

  # compute residuals and fitted values
  stdResid <- .glmStdResidCompute(model = model, residType = residType, options = options)
  fittedY  <- fitted(model)

  # decide on constant-information scale transformations of fitted values
  fittedY  <- .constInfoTransform(family, fittedY)
  xlabText <- .constInfoTransName(family)

  # breaks and limits for pretty plots
  xBreaks <- pretty(fittedY)
  xLimits <- range(xBreaks)

  yBreaks <- pretty(stdResid)
  yLimits <- range(yBreaks)

  # make plot
  thePlot <- ggplot2::ggplot(mapping = ggplot2::aes(x = x, y = y),
                             data = data.frame(y = stdResid,
                                               x = fittedY)) +
    jaspGraphs::geom_point() + #this is prettier: size = 4, shape = 1
    ggplot2::xlab(xlabText) +
    ggplot2::ylab(gettextf("Standardized %1s residual", residType)) +
    ggplot2::geom_smooth(formula = y ~ x, se = FALSE,
                         size = 0.6,
                         method = "loess",
                         method.args = list(degree = 1, family = "symmetric")) +
    ggplot2::scale_y_continuous(breaks = yBreaks, limits = yLimits) +
    ggplot2::scale_x_continuous(breaks = xBreaks, limits = xLimits) +
    jaspGraphs::geom_rangeframe() +
    jaspGraphs::themeJaspRaw()

  return(thePlot)
}



# Plots: Residuals vs. predictor
.glmPlotResVsPredictor <- function(jaspResults, dataset, options, ready, residType, position) {
  if (!ready)
    return()

  plotType <- switch(residType,
                     "deviance" = "devianceResidualVsPredictorPlot",
                     "Pearson"  = "pearsonResidualVsPredictorPlot",
                     "quantile" = "quantileResidualVsPredictorPlot")

  if (!options[[plotType]])
    return()

  predictors <- c(options[["covariates"]], options[["factors"]])

  glmPlotResVsPredictorContainer <- createJaspContainer(gettextf("%1s Residuals vs. Predictor Plots", .capitalize(residType)))
  glmPlotResVsPredictorContainer$dependOn(optionsFromObject = jaspResults[["modelSummary"]],
                                          options           = c(plotType, "seed", "setSeed"))
  glmPlotResVsPredictorContainer$position <- position
  jaspResults[["diagnosticsContainer"]][[plotType]] <- glmPlotResVsPredictorContainer


  if (!is.null(jaspResults[["glmModels"]])) {
    glmFullModel <- jaspResults[["glmModels"]][["object"]][["fullModel"]]
    for (predictor in predictors) {
      .glmCreatePlotPlaceholder(glmPlotResVsPredictorContainer,
                                index = predictor,
                                title = gettextf("Standardized %1$s residuals vs. %2$s", residType, predictor))

      .glmInsertPlot(glmPlotResVsPredictorContainer[[predictor]],
                     .glmFillPlotResVsPredictor,
                     residType = residType,
                     predictor = predictor,
                     model = glmFullModel,
                     options = options)
    }
  }
  return()
}

.glmFillPlotResVsPredictor <- function(residType, predictor, model, options) {

  # compute residuals
  stdResid <- .glmStdResidCompute(model = model, residType = residType, options = options)
  # get predictor values
  if (predictor %in% options[["factors"]]) {
    predictorVec <- factor(model$data[[predictor]])
  } else {
    predictorVec <- model$data[[predictor]]
  }

  # make plot
  d <- data.frame(y = stdResid,
                  x = predictorVec)

  yBreaks <- pretty(stdResid) #note that the breaks and limits work for y axis too
  yLimits <- range(yBreaks)

  if (is.factor(predictorVec)) {
    thePlot <- ggplot2::ggplot(mapping = ggplot2::aes(x = x, y = y),
                               data = d) +
      ggplot2::geom_boxplot() +
      jaspGraphs::geom_point() +
      ggplot2::xlab(gettext(predictor)) +
      ggplot2::ylab(gettextf("Standardized %1s residual", residType)) +
      ggplot2::scale_y_continuous(breaks = yBreaks, limits = yLimits) +
      jaspGraphs::geom_rangeframe() +
      jaspGraphs::themeJaspRaw()
  } else {
    xBreaks <- pretty(predictorVec)
    xLimits <- range(xBreaks)
    thePlot <- ggplot2::ggplot(mapping = ggplot2::aes(x = x, y = y),
                               data = d) +
      jaspGraphs::geom_point() +
      ggplot2::geom_smooth(formula = y ~ x, se = FALSE,
                           size = 0.6,
                           method = "loess",
                           method.args = list(degree = 1, family = "symmetric")) +
      ggplot2::xlab(gettext(predictor)) +
      ggplot2::ylab(gettextf("Standardized %1s residual", residType)) +
      ggplot2::scale_x_continuous(breaks = xBreaks, limits = xLimits) +
      ggplot2::scale_y_continuous(breaks = yBreaks, limits = yLimits) +
      jaspGraphs::geom_rangeframe() +
      jaspGraphs::themeJaspRaw()
  }
  return(thePlot)
}


# Plots: Partial residuals
.glmPlotResPartial <- function(jaspResults, dataset, options, ready, position) {
  if (!ready)
    return()

  if (!options[["partialResidualPlot"]])
    return()

  predictors <- c(options[["covariates"]], options[["factors"]])

  glmPlotResPartialContainer <- createJaspContainer(gettext("Partial Residual Plots"))
  glmPlotResPartialContainer$dependOn(optionsFromObject = jaspResults[["modelSummary"]],
                                      options           = "partialResidualPlot")
  glmPlotResPartialContainer$position <- position
  jaspResults[["diagnosticsContainer"]][["partialResidualPlot"]] <- glmPlotResPartialContainer


  if (!is.null(jaspResults[["glmModels"]])) {
    glmFullModel <- jaspResults[["glmModels"]][["object"]][["fullModel"]]
    for (predictor in predictors) {
      .glmCreatePlotPlaceholder(glmPlotResPartialContainer,
                                index = predictor,
                                title = gettextf("Partial residual plot for %1s", predictor))

      .glmInsertPlot(glmPlotResPartialContainer[[predictor]],
                     .glmFillPlotResPartial,
                     predictor = predictor,
                     model = glmFullModel,
                     options = options)
    }
  }
  return()
}

.glmFillPlotResPartial <- function(predictor, model, options) {

  # compute residuals
  partResidDf <- as.data.frame(resid(model, type = "partial"))
  partResid   <- partResidDf[[predictor]]

  yBreaks <- pretty(partResid)
  yLimits <- range(yBreaks)

  # get original predictor values
  if (predictor %in% options[["factors"]]) {
    predictorVec <- factor(model$data[[predictor]])
  } else {
    predictorVec <- model$data[[predictor]]
  }

  # make plot
  d <- data.frame(y = partResid,
                  x = predictorVec)
  if (is.factor(predictorVec)) {
    thePlot <- ggplot2::ggplot(mapping = ggplot2::aes(x = x, y = y),
                               data = d) +
      ggplot2::geom_boxplot() +
      jaspGraphs::geom_point() +
      ggplot2::xlab(gettext(predictor)) +
      ggplot2::ylab(gettextf("Partial residual for %1s", predictor)) +
      ggplot2::scale_y_continuous(breaks = yBreaks, limits = yLimits) +
      jaspGraphs::geom_rangeframe() +
      jaspGraphs::themeJaspRaw()
  } else {
    xBreaks <- pretty(predictorVec)
    xLimits <- range(xBreaks)
    thePlot <- ggplot2::ggplot(mapping = ggplot2::aes(x = x, y = y),
                               data = d) +
      jaspGraphs::geom_point() +
      ggplot2::geom_smooth(formula = y ~ x, se = FALSE,
                           size = 0.6,
                           method = "loess",
                           method.args = list(degree = 1, family = "symmetric")) +
      ggplot2::xlab(gettext(predictor)) +
      ggplot2::ylab(gettextf("Partial residual for %1s", predictor)) +
      ggplot2::scale_x_continuous(breaks = xBreaks, limits = xLimits) +
      ggplot2::scale_y_continuous(breaks = yBreaks, limits = yLimits) +
      jaspGraphs::geom_rangeframe() +
      jaspGraphs::themeJaspRaw()
  }
  return(thePlot)
}



# Plot: Working responses vs. linear predictor
.glmPlotZVsEta <- function(jaspResults, dataset, options, ready, position) {
  if (!ready)
    return()

  if (!options[["workingResponseVsLinearPredictorPlot"]])
    return()

  glmPlotZVsEtaContainer <- createJaspContainer(gettext("Plot: Working responses vs. linear predictor"))
  glmPlotZVsEtaContainer$dependOn(optionsFromObject = jaspResults[["modelSummary"]],
                                  options           = "workingResponseVsLinearPredictorPlot")
  glmPlotZVsEtaContainer$position <- position
  jaspResults[["diagnosticsContainer"]][["glmPlotZVsEta"]] <- glmPlotZVsEtaContainer

  if (!is.null(jaspResults[["glmModels"]])) {
    glmFullModel <- jaspResults[["glmModels"]][["object"]][["fullModel"]]
    .glmCreatePlotPlaceholder(glmPlotZVsEtaContainer,
                              index = "glmPlotZVsEta",
                              title = gettext("Plot: Working responses vs. linear predictor"))

    .glmInsertPlot(glmPlotZVsEtaContainer[["glmPlotZVsEta"]],
                   .glmFillPlotZVsEta,
                   model = glmFullModel,
                   options = options)
  }
  return()
}

.glmFillPlotZVsEta <- function(model, options) {

  # compute linear predictor eta and working responses z
  eta <- model[["linear.predictors"]]
  z <- resid(model, type="working") + eta

  # make plot
  xBreaks <- pretty(z)
  xLimits <- range(xBreaks)
  yBreaks <- pretty(eta)
  yLimits <- range(yBreaks)

  thePlot <- ggplot2::ggplot(mapping = ggplot2::aes(x = x,
                                                    y = y),
                             data = data.frame(x = z,
                                               y = eta)) +
    jaspGraphs::geom_point() +
    ggplot2::geom_smooth(formula = y ~ x, se = FALSE,
                         size = 0.6,
                         method = "loess",
                         method.args = list(degree = 1, family = "symmetric")) +
    ggplot2::xlab(gettext("Working responses, z")) +
    ggplot2::ylab(expression(paste("Linear predictor, ", hat(eta)))) +
    ggplot2::scale_x_continuous(breaks = xBreaks, limits = xLimits) +
    ggplot2::scale_y_continuous(breaks = yBreaks, limits = yLimits) +
    jaspGraphs::geom_rangeframe() +
    jaspGraphs::themeJaspRaw()

  return(thePlot)
}



# Table: GLM outliers
.glmOutlierTable <- function(jaspResults, dataset, options, ready, position, residType) {

  optionName <- switch(residType,
                       "quantile"              = "quantileResidualOutlierTable",
                       "standardized deviance" = "standardizedResidualOutlierTable",
                       "studentized deviance"  = "studentizedResidualOutlierTable")

  optionTopN <- switch(residType,
                       "quantile"              = "quantileResidualOutlierTableTopN",
                       "standardized deviance" = "standardizedResidualOutlierTableTopN",
                       "studentized deviance"  = "studentizedResidualOutlierTableTopN")

  if (!options[[optionName]] || !ready)
    return()

  if (is.null(jaspResults[["diagnosticsContainer"]][["outlierTables"]])) {
    glmOutlierTablesContainer <- createJaspContainer(gettext("Outliers Tables"))
    glmOutlierTablesContainer$dependOn(optionsFromObject = jaspResults[["modelSummary"]],
                                       options           = c("seed", "setSeed"))
    glmOutlierTablesContainer$position <- position
    jaspResults[["diagnosticsContainer"]][["outlierTables"]]     <- glmOutlierTablesContainer
  }

  outlierTable <- createJaspTable(gettextf("Table: Top n outliers based on %1s residuals", residType))
  outlierTable$dependOn(optionsFromObject   = jaspResults[["modelSummary"]],
                        options             = c(optionName, optionTopN, "seed", "setSeed"))
  outlierTable$showSpecifiedColumnsOnly <- TRUE

  outlierTable$addColumnInfo(name = "caseN",      title = gettext("Case Number"), type = "integer")
  outlierTable$addColumnInfo(name = "residScore", title = gettext("Residual"),    type = "number")

  jaspResults[["diagnosticsContainer"]][["outlierTables"]][[optionName]] <- outlierTable
  topN <- options[[optionTopN]]
  .glmOutlierTableFill(jaspResults, dataset, options, ready, residType, optionName, topN)
}

.glmOutlierTableFill <- function(jaspResults, dataset, options, ready, residType, optionName, topN) {
  if (!ready)
    return()

  if (!is.null(jaspResults[["glmModels"]])) {
    glmFullModel <- jaspResults[["glmModels"]][["object"]][["fullModel"]]
    if (residType == "quantile")
      jaspBase::.setSeedJASP(options)
    residVec       <- switch(residType,
                             "quantile" =  statmod::qresid(glmFullModel),
                             "standardized deviance" = rstandard(glmFullModel),
                             "studentized deviance"  = rstudent(glmFullModel))
    residDf <- data.frame(caseN       = seq.int(length(residVec)),
                          residScore  = residVec)
    residRankedDf <- residDf[order(abs(residVec), decreasing = TRUE), ]

    for (i in 1:topN) {
      jaspResults[["diagnosticsContainer"]][["outlierTables"]][[optionName]]$addRows(
        list(caseN = residRankedDf[i, "caseN"],
             residScore = residRankedDf[i, "residScore"])
      )
    }
  }
}

# Table: Multicollinearity
.glmMulticolliTable <- function(jaspResults, dataset, options, ready, position) {

  tableOptionsOn <- c(options[["tolerance"]],
                      options[["vif"]])

  if (!ready | !any(tableOptionsOn))
    return()

  if (length(c(options[["covariates"]], options[["factors"]])) == 1)
    .quitAnalysis("Multicollinearity analysis requires at least two predictors.")

  if (is.null(jaspResults[["diagnosticsContainer"]][["multicolliTable"]])) {
    multicolliTable <- createJaspTable(gettext("Multicollinearity Diagnostics"))
    multicolliTable$dependOn(optionsFromObject   = jaspResults[["modelSummary"]],
                             options             = c("tolerance", "vif"))
    multicolliTable$position <- position
    multicolliTable$showSpecifiedColumnsOnly <- TRUE
    jaspResults[["diagnosticsContainer"]][["multicolliTable"]] <- multicolliTable
  }


  jaspResults[["diagnosticsContainer"]][["multicolliTable"]]$addColumnInfo(name = "var", title = "", type = "string")

  if (is.null(jaspResults[["glmModels"]]))
    return()

  if (options[["tolerance"]])
    jaspResults[["diagnosticsContainer"]][["multicolliTable"]]$addColumnInfo(name = "tolerance", title = gettext("Tolerance"), type = "number")

  if (options[["vif"]])
    jaspResults[["diagnosticsContainer"]][["multicolliTable"]]$addColumnInfo(name = "VIF", title = gettext("VIF"), type = "number")

  glmFullModel <- jaspResults[["glmModels"]][["object"]][["fullModel"]]
  .glmMulticolliTableFill(jaspResults, dataset, options, ready, glmObj = glmFullModel)

}

.glmMulticolliTableFill <- function(jaspResults, dataset, options, ready, glmObj) {
  vif_obj       <- .vif.default(glmObj)

  if (is.matrix(vif_obj)) {
    var_names     <- rownames(vif_obj)
    n_var         <- length(var_names)
    vif_vec       <- vif_obj[,1]
    tolerance_vec <- 1/vif_vec
  }
  else {
    var_names     <- names(vif_obj)
    n_var         <- length(var_names)
    vif_vec       <- vif_obj
    tolerance_vec <- 1/vif_vec
  }

  for (i in 1:n_var) {
    jaspResults[["diagnosticsContainer"]][["multicolliTable"]]$addRows(list(var       = var_names[[i]],
                                                                            tolerance = tolerance_vec[[i]],
                                                                            VIF       = vif_vec[[i]]))
  }
}




# Reference grids: use the actual analysis data, not the unevaluated glm call.
.glmReferenceGrid <- function(fit, dataset, at = NULL, options = list()) {
  args <- list(object = fit, data = dataset, at = at, cov.keep = character(0))
  if (!is.null(fit$offset)) args$offset <- mean(fit$offset)
  do.call(emmeans::ref_grid, .glmAddCovariance(args, fit, dataset, options))
}

.glmModelVariables <- function(fit) {
  all.vars(stats::delete.response(stats::terms(fit)))
}

.glmOption <- function(options, name, default) {
  value <- options[[name]]
  if (is.null(value) || length(value) == 0L) default else value
}

.glmEmmWeights <- function(options) {
  .glmOption(options, "glmEmmWeights", "equal")
}

# Determine the estimate and interval by exact column names. emmeans uses
# different estimate and interval names for different GLM families and scales.
.glmEmmColumns <- function(result, estimates = TRUE) {
  nms <- names(result)
  se <- match("SE", nms)
  if (is.na(se) || se < 2L) stop(gettext("Could not identify the estimate and standard error."))
  pick <- function(candidates) {
    out <- intersect(candidates, nms)
    if (length(out)) out[1L] else NA_character_
  }
  list(estimate = nms[se - 1L], stat = pick(c("t.ratio", "z.ratio")),
       lower = pick(c("lower.CL", "asymp.LCL")), upper = pick(c("upper.CL", "asymp.UCL")))
}

.glmEmm <- function(jaspResults, dataset, options, ready, position) {
  if (!ready || !length(unlist(options[["marginalMeansVars"]]))) return()
  if (is.null(jaspResults[["emmContainer"]])) {
    container <- createJaspContainer(title = gettext("Estimated Marginal Means and Contrast Analysis"))
    container$position <- position
    container$dependOn(optionsFromObject = jaspResults[["modelSummary"]], options = c(
      "marginalMeansVars", "marginalMeansSd", "marginalMeansCi", "marginalMeansCiWidth",
      "marginalMeansComparison", "marginalMeansComparisonWith", "marginalMeansResponse",
      "marginalMeansContrast", "marginalMeansPAdjustment", "contrasts", "glmEmmWeights",
      "glmEmmAverageResponse", "glmEmmPairwise", "glmEmmContrastCI", "glmEmmSlopes", "glmEmmSlopeVar", "glmEffectsScale", "glmCovariance", "glmCluster", "glmClusters"))
    jaspResults[["emmContainer"]] <- container
  }
  .glmMarginalMeansTable(jaspResults, dataset, options, ready, position = 1)
  .glmContrastsTable(jaspResults, dataset, options, ready, position = 2)
  .glmAdditionalEmm(jaspResults, dataset, options)
  return()
}

.glmMarginalMeansTable <- function(jaspResults, dataset, options, ready, position) {
  container <- jaspResults[["emmContainer"]]
  if (!is.null(container[["emmSummary"]]) || is.null(jaspResults[["glmModels"]])) return()
  tab <- createJaspTable(title = gettext("Estimated Marginal Means"))
  tab$position <- position
  tab$showSpecifiedColumnsOnly <- TRUE
  container[["emmSummary"]] <- tab
  fit <- jaspResults[["glmModels"]][["object"]][["fullModel"]]
  vars <- unique(unlist(options[["marginalMeansVars"]]))
  response <- isTRUE(options[["marginalMeansResponse"]])
  averageResponse <- response && isTRUE(options[["glmEmmAverageResponse"]])
  ci <- .glmOption(options, "marginalMeansCiWidth", 0.95)
  at <- list()
  res <- tryCatch({
    if (!all(vars %in% .glmModelVariables(fit)))
      stop(gettext("Select variables that occur in the fitted model."))
    for (v in intersect(vars, options[["covariates"]])) {
      x <- stats::model.frame(fit)[[v]]
      if (is.null(x)) x <- dataset[[v]]
      at[[v]] <- mean(x, na.rm = TRUE) + c(-1, 0, 1) * options[["marginalMeansSd"]] * stats::sd(x, na.rm = TRUE)
      at[[v]] <- unique(at[[v]])
    }
    grid <- .glmReferenceGrid(fit, dataset, at, options)
    if (averageResponse) grid <- emmeans::regrid(grid, transform = "response")
    emm <- emmeans::emmeans(grid, specs = vars, weights = .glmEmmWeights(options))
    type <- if (response) "response" else "link"
    out <- as.data.frame(summary(emm, infer = c(TRUE, FALSE), level = ci, type = type))
    # Use a response-scale Wald test when the response scale is requested.
    testGrid <- if (response) emmeans::regrid(emm, transform = "response") else emm
    tst <- if (isTRUE(options[["marginalMeansComparison"]]))
      as.data.frame(emmeans::test(testGrid, null = options[["marginalMeansComparisonWith"]])) else NULL
    list(emm = emm, out = out, test = tst, at = at, cols = .glmEmmColumns(out),
         testCols = if (!is.null(tst)) .glmEmmColumns(tst) else NULL)
  }, error = function(e) e)
  if (inherits(res, "error")) {
    tab$setError(gettextf("Estimated marginal means could not be calculated: %s", conditionMessage(res)))
    return()
  }
  out <- res$out
  cols <- res$cols
  for (v in vars) tab$addColumnInfo(name = v, title = jaspBase::decodeColNames(v), type = if (is.numeric(out[[v]])) "number" else "string")
  if (isTRUE(options[["marginalMeansContrast"]])) tab$addColumnInfo(name = "Level", title = gettext("Level"), type = "integer")
  tab$addColumnInfo(name = "estimate", title = if (response) gettext("Estimated mean") else gettext("Linear predictor"), type = "number")
  tab$addColumnInfo(name = "se", title = gettext("SE"), type = "number")
  if ("df" %in% names(out)) tab$addColumnInfo(name = "df", title = gettext("df"), type = "number")
  if (isTRUE(options[["marginalMeansCi"]])) {
    tab$addColumnInfo(name = "lowerCI", title = gettext("Lower"), type = "number", overtitle = gettextf("%s%% CI", 100 * ci))
    tab$addColumnInfo(name = "upperCI", title = gettext("Upper"), type = "number", overtitle = gettextf("%s%% CI", 100 * ci))
  }
  tst <- res$test
  if (!is.null(tst)) {
    stat <- res$testCols$stat
    tab$addColumnInfo(name = "stat", title = if (identical(stat, "t.ratio")) gettext("t") else gettext("z"), type = "number")
    tab$addColumnInfo(name = "pval", title = gettext("p"), type = "pvalue")
    tab$addFootnote(gettextf("Wald test against %s on the reported scale.", options[["marginalMeansComparisonWith"]]))
    if (response && !averageResponse) tab$addFootnote(gettext("Back-transformed intervals may disagree with response-scale Wald tests."))
  }
  for (i in seq_len(nrow(out))) {
    row <- lapply(out[i, vars, drop = FALSE], function(x) if (is.factor(x)) as.character(x) else x)
    if (isTRUE(options[["marginalMeansContrast"]])) row$Level <- i
    row$estimate <- out[[cols$estimate]][i]
    row$se <- out$SE[i]
    if ("df" %in% names(out)) row$df <- out$df[i]
    if (isTRUE(options[["marginalMeansCi"]])) {
      row$lowerCI <- if (!is.na(cols$lower)) out[[cols$lower]][i] else NA_real_
      row$upperCI <- if (!is.na(cols$upper)) out[[cols$upper]][i] else NA_real_
    }
    if (!is.null(tst)) {
      row$stat <- if (!is.na(stat)) tst[[stat]][i] else NA_real_
      row$pval <- tst$p.value[i]
    }
    tab$addRows(row)
  }
  .glmEmmNotes(tab, res$emm, options, response, averageResponse, fit)
  if (.glmOption(options, "glmCovariance", "model") != "model") tab$addFootnote(.glmCovarianceNote(options))
  state <- createJaspState()
  state$object <- list(emm = res$emm, emmTable = out, at = res$at)
  container[["emmResults"]] <- state
}

.glmEmmNotes <- function(tab, emm, options, response, averageResponse, fit) {
  averaged <- emm@misc$avgd.over
  if (length(averaged)) tab$addFootnote(gettextf("Averaged over: %s.", paste(jaspBase::decodeColNames(averaged), collapse = ", ")))
  tab$addFootnote(if (.glmEmmWeights(options) == "proportional") gettext("Proportional factor weights.") else gettext("Equal factor weights."))
  tab$addFootnote(if (!response) gettext("Estimates are on the link scale.") else if (averageResponse)
    gettext("Averaged on the response scale (delta method).") else
    gettext("Averaged on the link scale, then back-transformed."))
  if (!is.null(fit$offset)) tab$addFootnote(gettext("Offset held at its mean on the link scale."))
}

# Shared contrast/trend output; locate columns by name, not position.
.glmEmmInferenceTable <- function(tab, result, vars = character(), ci = 0.95, showCI = TRUE) {
  cols <- tryCatch(.glmEmmColumns(result), error = function(e) e)
  if (inherits(cols, "error")) { tab$setError(conditionMessage(cols)); return() }
  for (v in vars) if (v %in% names(result))
    tab$addColumnInfo(name = v, title = jaspBase::decodeColNames(v), type = if (is.numeric(result[[v]])) "number" else "string")
  tab$addColumnInfo(name = "estimate", title = gettext("Estimate"), type = "number")
  tab$addColumnInfo(name = "se", title = gettext("SE"), type = "number")
  if ("df" %in% names(result)) tab$addColumnInfo(name = "df", title = gettext("df"), type = "number")
  if (!is.na(cols$stat)) tab$addColumnInfo(name = "stat", title = if (cols$stat == "t.ratio") gettext("t") else gettext("z"), type = "number")
  if ("p.value" %in% names(result)) tab$addColumnInfo(name = "pval", title = gettext("p"), type = "pvalue")
  if (showCI && !is.na(cols$lower) && !is.na(cols$upper)) {
    tab$addColumnInfo(name = "lowerCI", title = gettext("Lower"), type = "number", overtitle = gettextf("%s%% CI", 100 * ci))
    tab$addColumnInfo(name = "upperCI", title = gettext("Upper"), type = "number", overtitle = gettextf("%s%% CI", 100 * ci))
  }
  for (i in seq_len(nrow(result))) {
    row <- lapply(result[i, intersect(vars, names(result)), drop = FALSE], function(x) if (is.factor(x)) as.character(x) else x)
    row$estimate <- result[[cols$estimate]][i]; row$se <- result$SE[i]
    if ("df" %in% names(result)) row$df <- result$df[i]
    if (!is.na(cols$stat)) row$stat <- result[[cols$stat]][i]
    if ("p.value" %in% names(result)) row$pval <- result$p.value[i]
    if (showCI && !is.na(cols$lower) && !is.na(cols$upper)) {
      row$lowerCI <- result[[cols$lower]][i]; row$upperCI <- result[[cols$upper]][i]
    }
    tab$addRows(row)
  }
}

.glmContrastCoefficients <- function(values) {
  vapply(as.character(unlist(values)), function(x) {
    if (!grepl("^[0-9eE+*/().[:space:]-]+$", x)) stop(gettext("Invalid contrast coefficient."))
    ans <- eval(parse(text = x), envir = baseenv())
    if (!is.numeric(ans) || length(ans) != 1L || !is.finite(ans)) stop(gettext("Invalid contrast coefficient."))
    ans
  }, numeric(1))
}

# Effects use their own scale. Response-scale contrasts average predictions
# on that scale before contrasting, matching the response-scale trends.
.glmEffectsGrid <- function(fit, dataset, vars, at, options) {
  grid <- .glmReferenceGrid(fit, dataset, at, options)
  if (.glmOption(options, "glmEffectsScale", "response") == "response")
    grid <- emmeans::regrid(grid, transform = "response")
  emmeans::emmeans(grid, specs = vars, weights = .glmEmmWeights(options))
}

.glmContrastsTable <- function(jaspResults, dataset, options, ready, position) {
  container <- jaspResults[["emmContainer"]]
  if (!isTRUE(options[["marginalMeansContrast"]]) || !is.null(container[["contrastsTable"]]) || is.null(container[["emmResults"]])) return()
  tab <- createJaspTable(gettext("Custom Contrasts")); tab$position <- position
  tab$showSpecifiedColumnsOnly <- TRUE; container[["contrastsTable"]] <- tab
  state <- container[["emmResults"]]$object
  vars <- unique(unlist(options[["marginalMeansVars"]]))
  fit <- jaspResults[["glmModels"]][["object"]][["fullModel"]]
  response <- .glmOption(options, "glmEffectsScale", "response") == "response"
  adj <- .glmOption(options, "marginalMeansPAdjustment", "none")
  ci <- .glmOption(options, "marginalMeansCiWidth", 0.95)
  showCI <- isTRUE(.glmOption(options, "glmEmmContrastCI", TRUE))
  result <- tryCatch({
    contrs <- list()
    for (cont in options[["contrasts"]]) {
      if (!isTRUE(cont$isContrast)) next
      values <- .glmContrastCoefficients(cont$values)
      if (length(values) && any(values != 0)) contrs[[cont$name]] <- values
    }
    if (!length(contrs)) return()
    target <- .glmEffectsGrid(fit, dataset, vars, state$at, options)
    cobj <- emmeans::contrast(target, method = contrs, adjust = adj)
    as.data.frame(summary(cobj, infer = c(showCI, TRUE), level = ci, adjust = adj, type = "link"))
  }, error = function(e) e)
  if (inherits(result, "error")) { tab$setError(conditionMessage(result)); return() }
  .glmEmmInferenceTable(tab, result, "contrast", ci, showCI)
  tab$addFootnote(if (response) gettext("Response-scale differences (reference grid; delta method).") else gettext("Contrasts are on the link scale."))
  tab$addFootnote(gettextf("Adjustment: %s. Interval and test adjustments may differ.", adj))
  if (.glmOption(options, "glmCovariance", "model") != "model") tab$addFootnote(.glmCovarianceNote(options))
}

.glmAdditionalEmm <- function(jaspResults, dataset, options) {
  container <- jaspResults[["emmContainer"]]
  if (is.null(container[["emmResults"]])) return()
  state <- container[["emmResults"]]$object
  vars <- unique(unlist(options[["marginalMeansVars"]]))
  ci <- .glmOption(options, "marginalMeansCiWidth", 0.95)
  adj <- .glmOption(options, "marginalMeansPAdjustment", "none")
  response <- .glmOption(options, "glmEffectsScale", "response") == "response"
  fit <- jaspResults[["glmModels"]][["object"]][["fullModel"]]
  showCI <- isTRUE(.glmOption(options, "glmEmmContrastCI", TRUE))
  if (isTRUE(options[["glmEmmPairwise"]]) && is.null(container[["pairwiseTable"]])) {
    tab <- createJaspTable(gettext("Pairwise Comparisons (Conditional Effects)")); tab$position <- 3
    tab$showSpecifiedColumnsOnly <- TRUE; container[["pairwiseTable"]] <- tab
    by <- if (length(vars) > 1L) vars[-1L] else NULL
    result <- tryCatch({
      target <- .glmEffectsGrid(fit, dataset, vars, state$at, options)
      obj <- emmeans::contrast(target, method = "pairwise", by = by, adjust = adj)
      as.data.frame(summary(obj, infer = c(showCI, TRUE), level = ci, adjust = adj, type = "link"))
    }, error = function(e) e)
    if (inherits(result, "error")) tab$setError(conditionMessage(result)) else {
      .glmEmmInferenceTable(tab, result, c(by, "contrast"), ci, showCI)
      tab$addFootnote(gettextf("Pairwise comparisons of %s within conditioning groups.", jaspBase::decodeColNames(vars[1L])))
      tab$addFootnote(if (response) gettext("Response-scale differences (reference grid; delta method).") else gettext("Differences on the link scale."))
      tab$addFootnote(gettextf("Adjustment within each conditioning group: %s.", adj))
      if (.glmOption(options, "glmCovariance", "model") != "model") tab$addFootnote(.glmCovarianceNote(options))
    }
  }
  slope <- .glmOption(options, "glmEmmSlopeVar", "")
  if (isTRUE(options[["glmEmmSlopes"]]) && nzchar(slope) && is.null(container[["slopesTable"]])) {
    tab <- createJaspTable(if (response) gettext("Conditional Slopes (Response Scale)") else gettext("Conditional Slopes (Link Scale)")); tab$position <- 4
    tab$showSpecifiedColumnsOnly <- TRUE; container[["slopesTable"]] <- tab
    result <- tryCatch({
      if (!slope %in% .glmModelVariables(fit) || !is.numeric(dataset[[slope]])) stop(gettext("Select a continuous predictor included in the fitted model."))
      args <- list(object = fit, specs = vars, var = slope, data = dataset,
                   at = state$at, weights = .glmEmmWeights(options), cov.keep = character(0))
      if (!is.null(fit$offset)) args$offset <- mean(fit$offset)
      if (response) args$regrid <- "response"
      trends <- do.call(emmeans::emtrends, .glmAddCovariance(args, fit, dataset, options))
      as.data.frame(summary(trends, infer = c(TRUE, TRUE), level = ci, adjust = "none"))
    }, error = function(e) e)
    if (inherits(result, "error")) tab$setError(conditionMessage(result)) else {
      .glmEmmInferenceTable(tab, result, vars, ci, TRUE)
      tab$addFootnote(gettextf("Slopes for %s on the reference grid. Unadjusted tests against zero.", jaspBase::decodeColNames(slope)))
      if (response) tab$addFootnote(gettext("Response-scale slopes: numerical differentiation and delta method."))
      if (.glmOption(options, "glmCovariance", "model") != "model") tab$addFootnote(.glmCovarianceNote(options))
    }
  }
}

# Local plot themes. Never change the global ggplot2 theme or evaluate user code.
.glmPlotThemeOptions <- function() {
  c("glmPlotTheme", "glmThemeBase", "glmThemeFont", "glmThemeSize",
    "glmThemePanel", "glmThemeBackground", "glmThemeMajorGrid", "glmThemeMinorGrid",
    "glmThemeBorder", "glmThemeAxisLines", "glmThemeAxisAngle", "glmThemeBoldLabels",
    "glmPalette", "glmManualPalette", "glmPointSize", "glmPointAlpha", "glmLineWidth", "glmEstimateSize",
    "glmBandAlpha", "glmViolinWidth", "glmViolinAlpha", "glmTitle", "glmXLabel", "glmYLabel",
    "glmColourLabel", "glmLineLabel", "glmLogX", "glmLogY", "glmFlip", "glmCustomPlot", "glmCustomPlotCode")
}

.glmThemeColour <- function(value, label) {
  if (!is.character(value) || length(value) != 1L || is.na(value) || !nzchar(trimws(value)))
    stop(gettextf("Invalid colour for %s.", label))
  value <- trimws(value)
  tryCatch(grDevices::col2rgb(value, alpha = TRUE), error = function(e)
    stop(gettextf("Invalid colour for %s. Use an R colour name or a hexadecimal colour.", label)))
  value
}

.glmPlotTheme <- function(options = list()) {
  choice <- .glmOption(options, "glmPlotTheme", "jasp")
  if (identical(choice, "jasp")) return(jaspGraphs::themeJaspRaw())

  # Only explicitly supported complete themes can be selected.
  themes <- list(grey = ggplot2::theme_grey, bw = ggplot2::theme_bw,
    classic = ggplot2::theme_classic, minimal = ggplot2::theme_minimal,
    light = ggplot2::theme_light, dark = ggplot2::theme_dark,
    linedraw = ggplot2::theme_linedraw, void = ggplot2::theme_void)
  if (choice %in% names(themes)) return(themes[[choice]]())
  if (identical(choice, "publication")) {
    return(ggplot2::theme_classic(base_size = 12, base_family = "serif") +
      ggplot2::theme(axis.title = ggplot2::element_text(face = "bold"),
        strip.background = ggplot2::element_blank(), strip.text = ggplot2::element_text(face = "bold"),
        legend.key = ggplot2::element_blank(),
        plot.title = ggplot2::element_text(face = "bold")))
  }
  if (identical(choice, "presentation")) {
    return(ggplot2::theme_minimal(base_size = 17, base_family = "sans") +
      ggplot2::theme(panel.grid.minor = ggplot2::element_blank(),
        axis.title = ggplot2::element_text(face = "bold"),
        strip.text = ggplot2::element_text(face = "bold"),
        plot.title = ggplot2::element_text(face = "bold")))
  }
  if (!identical(choice, "custom")) stop(gettext("Unknown plot theme."))

  base <- .glmOption(options, "glmThemeBase", "classic")
  if (!base %in% c("classic", "minimal", "bw", "light")) stop(gettext("Unknown custom base theme."))
  font <- .glmOption(options, "glmThemeFont", "sans")
  if (!is.character(font) || length(font) != 1L || is.na(font)) stop(gettext("Invalid font family."))
  font <- trimws(font)
  if (!nzchar(font)) font <- "sans"
  size <- .glmOption(options, "glmThemeSize", 12)
  angle <- .glmOption(options, "glmThemeAxisAngle", 0)
  if (!is.numeric(size) || length(size) != 1L || !is.finite(size) || size < 6 || size > 36)
    stop(gettext("Font size must be between 6 and 36 points."))
  if (!is.numeric(angle) || length(angle) != 1L || !is.finite(angle) || angle < 0 || angle > 90)
    stop(gettext("Axis label angle must be between 0 and 90 degrees."))
  panel <- .glmThemeColour(.glmOption(options, "glmThemePanel", "white"), gettext("panel background"))
  background <- .glmThemeColour(.glmOption(options, "glmThemeBackground", "white"), gettext("plot background"))
  # Explicit settings override the chosen base, making a saved custom theme reproducible.
  grid <- function(on, colour, width) {
    if (isTRUE(on)) ggplot2::element_line(colour = colour, linewidth = width) else ggplot2::element_blank()
  }
  face <- if (isTRUE(.glmOption(options, "glmThemeBoldLabels", FALSE))) "bold" else "plain"
  themes[[base]](base_size = size, base_family = font) + ggplot2::theme(
    panel.background = ggplot2::element_rect(fill = panel, colour = NA),
    plot.background = ggplot2::element_rect(fill = background, colour = NA),
    legend.background = ggplot2::element_rect(fill = background, colour = NA),
    legend.key = ggplot2::element_rect(fill = background, colour = NA),
    panel.grid.major = grid(.glmOption(options, "glmThemeMajorGrid", FALSE), "grey85", .35),
    panel.grid.minor = grid(.glmOption(options, "glmThemeMinorGrid", FALSE), "grey92", .2),
    panel.border = if (isTRUE(.glmOption(options, "glmThemeBorder", FALSE)))
      ggplot2::element_rect(fill = NA, colour = "black", linewidth = .5) else ggplot2::element_blank(),
    axis.line = grid(.glmOption(options, "glmThemeAxisLines", TRUE), "black", .5),
    axis.text.x = ggplot2::element_text(angle = angle, hjust = if (angle == 0) .5 else 1,
      vjust = if (angle == 90) .5 else 1),
    axis.title = ggplot2::element_text(face = face),
    legend.title = ggplot2::element_text(face = face),
    strip.text = ggplot2::element_text(face = face))
}

# Model visualisation, using the same fitted model and reference-grid conventions.
.glmPredictionPlot <- function(jaspResults, dataset, options, ready, position) {
  x <- .glmOption(options, "glmPlotX", "")
  if (!ready || !nzchar(x) || !is.null(jaspResults[["predictionPlot"]]) || is.null(jaspResults[["glmModels"]])) return()
  container <- createJaspContainer(gettext("Model Plot")); container$position <- position
  container$dependOn(optionsFromObject = jaspResults[["modelSummary"]], options = c(
    "glmPlotX", "glmPlotGroup", "glmPlotLine", "glmPlotFacet", "glmPlotY", "glmPlotMode", "glmPlotObservations",
    "glmPlotViolins", "glmPlotJitterX", "glmPlotJitterY", "glmPlotCI", "glmPlotCILevel", "glmPlotLegend", "glmPlotXLimits", "glmPlotXMin", "glmPlotXMax",
    "glmPlotYLimits", "glmPlotYMin", "glmPlotYMax", "glmEmmWeights", "glmCovariance", "glmCluster", "glmClusters", .glmPlotThemeOptions()))
  jaspResults[["predictionPlot"]] <- container
  .glmCreatePlotPlaceholder(container, index = "plot", title = gettext("Fitted Model"))
  state <- jaspResults[["glmPlotSummaryCache"]]
  if (is.null(state)) {
    state <- createJaspState()
    state$dependOn(optionsFromObject = jaspResults[["modelSummary"]], options = c("glmPlotX", "glmPlotGroup", "glmPlotLine", "glmPlotFacet", "glmPlotY", "glmPlotMode", "glmPlotCILevel", "glmPlotXLimits", "glmPlotXMin", "glmPlotXMax", "glmEmmWeights", "glmCovariance", "glmCluster", "glmClusters"))
    jaspResults[["glmPlotSummaryCache"]] <- state
  }
  .glmInsertPlot(container[["plot"]], .glmFillPredictionPlot,
                 model = jaspResults[["glmModels"]][["object"]][["fullModel"]], dataset = dataset, options = options, cache = state)
}

.glmFillPredictionPlot <- function(model, dataset, options, cache = NULL) {
  x <- .glmOption(options, "glmPlotX", "")
  colour <- .glmOption(options, "glmPlotGroup", "")
  line <- .glmOption(options, "glmPlotLine", "")
  facet <- .glmOption(options, "glmPlotFacet", "")
  vars <- c(x, colour[nzchar(colour)], line[nzchar(line)], facet[nzchar(facet)])
  if (anyDuplicated(vars) || !all(vars %in% .glmModelVariables(model)))
    stop(gettext("Choose distinct variables included in the fitted model."))
  mf <- stats::model.frame(model)
  xval <- mf[[x]]
  if (is.null(xval)) xval <- dataset[[x]]
  continuous <- is.numeric(xval) && is.null(model$xlevels[[x]])
  xlim <- if (isTRUE(options[["glmPlotXLimits"]]) && continuous) c(options[["glmPlotXMin"]], options[["glmPlotXMax"]]) else NULL
  ylim <- if (isTRUE(options[["glmPlotYLimits"]])) c(options[["glmPlotYMin"]], options[["glmPlotYMax"]]) else NULL
  if ((!is.null(xlim) && (!all(is.finite(xlim)) || diff(xlim) <= 0)) || (!is.null(ylim) && (!all(is.finite(ylim)) || diff(ylim) <= 0)))
    stop(gettext("Axis minima must be smaller than axis maxima."))
  at <- list()
  if (continuous) {
    limits <- if (is.null(xlim)) range(xval, na.rm = TRUE) else xlim
    at[[x]] <- seq(limits[1L], limits[2L], length.out = 101L)
  }
  mode <- .glmOption(options, "glmPlotMode", "marginal")
  response <- .glmOption(options, "glmPlotY", "response") == "response"
  if (mode == "conditional") {
    for (v in setdiff(.glmModelVariables(model), vars)) {
      value <- mf[[v]]
      if (is.null(value)) value <- dataset[[v]]
      if (!is.null(model$xlevels[[v]])) at[[v]] <- model$xlevels[[v]][1L]
      else if (is.factor(value)) at[[v]] <- levels(value)[1L]
      else if (is.numeric(value)) at[[v]] <- mean(value, na.rm = TRUE)
    }
  }
  averageResponse <- response && mode == "marginalResponse"
  ci <- .glmOption(options, "glmPlotCILevel", 0.95)
  key <- list(vars = vars, at = at, mode = mode, response = response, ci = ci, weights = .glmEmmWeights(options), covariance = .glmOption(options, "glmCovariance", "model"), cluster = .glmOption(options, "glmCluster", ""), clusters = .glmOption(options, "glmClusters", character()))
  cached <- if (is.null(cache)) NULL else cache$object
  if (!is.null(cached) && identical(cached$key, key)) out <- cached$value else {
    grid <- .glmReferenceGrid(model, dataset, at, options)
    if (averageResponse) grid <- emmeans::regrid(grid, transform = "response")
    emm <- emmeans::emmeans(grid, specs = vars, weights = .glmEmmWeights(options))
    out <- as.data.frame(summary(emm, infer = c(TRUE, FALSE), type = if (response) "response" else "link", level = ci))
    if (!is.null(cache)) cache$object <- list(key = key, value = out)
  }
  cols <- .glmEmmColumns(out)
  pdat <- data.frame(x = out[[x]], y = out[[cols$estimate]],
                     lo = if (is.na(cols$lower)) NA_real_ else out[[cols$lower]],
                     hi = if (is.na(cols$upper)) NA_real_ else out[[cols$upper]])
  # Separate aesthetics, but group lines, intervals and observations by the
  # full combination of the selected factors. Keep model factor order.
  getFactor <- function(data, variable) {
    if (!nzchar(variable)) return(factor(rep("All", nrow(data))))
    lev <- model$xlevels[[variable]]
    if (is.null(lev)) lev <- levels(mf[[variable]])
    if (is.null(lev)) stop(gettext("Select categorical variables for colour, line type and panels."))
    factor(data[[variable]], levels = lev)
  }
  addGroups <- function(data, source) {
    data$colourGroup <- getFactor(source, colour)
    data$lineGroup <- getFactor(source, line)
    data$panel <- getFactor(source, facet)
    data$group <- interaction(data$colourGroup, data$lineGroup, drop = FALSE, lex.order = TRUE, sep = "\u001f")
    data
  }
  pdat <- addGroups(pdat, out)
  useColour <- nzchar(colour)
  useLine <- nzchar(line)
  if (useLine && nlevels(pdat$lineGroup) > 6L)
    stop(gettext("Line types support up to six levels. Use colour or panels for larger factors."))
  # Explicit subgroup centres on categorical axes align the raw data,
  # violins, estimates and intervals even with missing cells.
  xLevels <- if (!continuous) {
    if (!is.null(model$xlevels[[x]])) model$xlevels[[x]] else unique(as.character(xval))
  } else NULL
  nGroups <- nlevels(pdat$group)
  subgroupWidth <- 0.8 / nGroups
  plotX <- function(data) {
    if (continuous) return(as.numeric(data$x))
    as.numeric(factor(data$x, levels = xLevels)) +
      (as.integer(data$group) - (nGroups + 1) / 2) * subgroupWidth
  }
  pdat$xplot <- plotX(pdat)
  p <- ggplot2::ggplot(pdat, ggplot2::aes(x = xplot, y = y, group = group))
  if (useColour) p <- p + ggplot2::aes(colour = colourGroup)
  if (useLine) p <- p + ggplot2::aes(linetype = lineGroup)
  if (useLine && !continuous) p <- p + ggplot2::aes(shape = lineGroup)
  showObs <- response && isTRUE(options[["glmPlotObservations"]])
  showViolins <- response && !continuous && isTRUE(options[["glmPlotViolins"]]) &&
    !(family(model)$family == "binomial" && all(model$prior.weights == 1))
  if (showObs || showViolins) {
    y <- stats::model.response(mf)
    if (is.factor(y)) y <- as.numeric(y) - 1L
    if (is.matrix(y)) y <- y[, 1L] / rowSums(y)
    obs <- addGroups(data.frame(x = xval, y = as.numeric(y)), mf)
    obs$xplot <- plotX(obs)
    obs$violinGroup <- interaction(obs$x, obs$group, drop = TRUE)
    if (showViolins) {
      # Densities of observed responses, never a confidence distribution.
      # A violin needs at least two finite observations in a subgroup.
      valid <- is.finite(obs$y) & is.finite(obs$xplot)
      vdat <- obs[valid, , drop = FALSE]
      cell <- interaction(vdat$panel, vdat$violinGroup, drop = TRUE)
      counts <- ave(vdat$y, cell, FUN = length)
      vdat <- vdat[counts >= 2L, , drop = FALSE]
      if (nrow(vdat)) {
        vmap <- ggplot2::aes(x = xplot, y = y, group = violinGroup)
        if (useColour) {
          vmap$fill <- ggplot2::aes(fill = colourGroup)$fill
          vmap$colour <- ggplot2::aes(colour = colourGroup)$colour
        }
        if (useLine) vmap$linetype <- ggplot2::aes(linetype = lineGroup)$linetype
        vargs <- list(data = vdat, mapping = vmap, inherit.aes = FALSE,
                      width = .glmOption(options, "glmViolinWidth", .9) * subgroupWidth, orientation = "x", trim = TRUE,
                      scale = "width", alpha = .glmOption(options, "glmViolinAlpha", .2), show.legend = FALSE)
        if (!useColour) { vargs$fill <- "grey75"; vargs$colour <- "grey45" }
        p <- p + do.call(ggplot2::geom_violin, vargs)
      }
    }
    if (showObs) {
      obsMap <- ggplot2::aes(x = xplot, y = y)
      if (useColour) obsMap$colour <- ggplot2::aes(colour = colourGroup)$colour
      if (useLine) obsMap$shape <- ggplot2::aes(shape = lineGroup)$shape
      jitterX <- .glmOption(options, "glmPlotJitterX", if (continuous) 0 else 0.1)
      jitterY <- .glmOption(options, "glmPlotJitterY", 0)
      if (any(!is.finite(c(jitterX, jitterY))) || any(c(jitterX, jitterY) < 0))
        stop(gettext("Jitter must be non-negative and finite."))
      if (!continuous) jitterX <- jitterX * subgroupWidth
      obsLayer <- list(data = obs, mapping = obsMap, inherit.aes = FALSE, alpha = .glmOption(options, "glmPointAlpha", .35), size = .glmOption(options, "glmPointSize", 1.5),
                       show.legend = FALSE, position = ggplot2::position_jitter(width = jitterX, height = jitterY, seed = 1))
      if (!useColour) obsLayer$colour <- "grey45"
      p <- p + do.call(ggplot2::geom_point, obsLayer)
    }
  }
  if (continuous) {
    if (isTRUE(options[["glmPlotCI"]])) {
      # Explicit mapping prevents inheritance of linetype by the ribbon.
      ribbon <- ggplot2::aes(x = xplot, ymin = lo, ymax = hi, group = group)
      if (useColour) ribbon$fill <- ggplot2::aes(fill = colourGroup)$fill
      p <- p + ggplot2::geom_ribbon(mapping = ribbon, inherit.aes = FALSE, alpha = .glmOption(options, "glmBandAlpha", .16), colour = NA, show.legend = FALSE)
    }
    p <- p + ggplot2::geom_line(linewidth = .glmOption(options, "glmLineWidth", .9))
  } else {
    if (isTRUE(options[["glmPlotCI"]])) p <- p + ggplot2::geom_errorbar(ggplot2::aes(ymin = lo, ymax = hi), width = min(0.12, subgroupWidth * 0.6))
    if (useColour || useLine) p <- p + ggplot2::geom_line(linewidth = .glmOption(options, "glmLineWidth", .9))
    p <- p + ggplot2::geom_point(size = .glmOption(options, "glmEstimateSize", 2.5))
    p <- p + ggplot2::scale_x_continuous(breaks = seq_along(xLevels), labels = xLevels)
  }
  if (nzchar(facet)) p <- p + ggplot2::facet_wrap(~panel)
  colourLabel <- if (useColour) jaspBase::decodeColNames(colour) else NULL
  lineLabel <- if (useLine) jaspBase::decodeColNames(line) else NULL
  subtitle <- if (mode == "conditional") gettext("Other factors: reference levels; other covariates: means.") else if (averageResponse)
    gettext("Other factors averaged on the response scale; other covariates held at means.") else
    gettext("Other factors averaged on the link scale; other covariates held at means.")
  if (mode != "conditional") subtitle <- paste(subtitle, if (.glmEmmWeights(options) == "proportional") gettext("Proportional factor weights.") else gettext("Equal factor weights."))
  if (!is.null(model$offset)) subtitle <- paste(subtitle, gettext("Offset held at mean."))
  if (continuous && !is.null(xlim) && (xlim[1L] < min(xval) || xlim[2L] > max(xval)))
    subtitle <- paste(subtitle, gettext("The selected range includes extrapolation."))
  if (isTRUE(options[["glmPlotViolins"]]) && !showViolins)
    subtitle <- paste(subtitle, gettext("Violins require a categorical axis and non-Bernoulli responses on the response scale."))
  if (showViolins) subtitle <- paste(subtitle, gettext("Violins show observed distributions."))
  if (.glmOption(options, "glmCovariance", "model") != "model" && isTRUE(options[["glmPlotCI"]])) subtitle <- paste(subtitle, .glmCovarianceNote(options))
  yLabel <- if (response) gettextf("Estimated mean: %s", jaspBase::decodeColNames(options[["dependent"]])) else gettext("Linear predictor (link scale)")
  p <- p + ggplot2::labs(x = jaspBase::decodeColNames(x), y = yLabel, colour = colourLabel, linetype = lineLabel, shape = lineLabel, subtitle = subtitle)
  .glmStylePlot(p, options, continuous, xlim, ylim, if (useColour) nlevels(pdat$colourGroup) else 0L)
}

# Additional inference and normative tools (Regression Plus).
# Robust covariances change inference, not the conditional distribution.
.glmAlignedData <- function(fit, dataset) {
  mf <- stats::model.frame(fit)
  idx <- match(rownames(mf), rownames(dataset))
  if (anyNA(idx) || anyDuplicated(idx)) stop(gettext("Could not align fitted observations with the data."))
  dataset[idx, , drop = FALSE]
}

.glmCovarianceMatrix <- function(fit, dataset, options) {
  method <- .glmOption(options, "glmCovariance", "model")
  if (method == "model") return(stats::vcov(fit))
  if (method == "multiCluster") return(.glmMultiClusterResult(fit,dataset,options)$vcov)
  x <- stats::model.matrix(fit); n <- nrow(x); p <- ncol(x)
  w <- fit$prior.weights; mu <- stats::fitted(fit); y <- fit$y
  fam <- stats::family(fit); dmu <- fam$mu.eta(fit$linear.predictors); v <- fam$variance(mu)
  if (!isTRUE(fit$converged) || fit$rank != p || p == 0L || any(!is.finite(stats::coef(fit))) ||
      n <= p || any(w <= 0) || any(!is.finite(c(x, y, w, mu, dmu, v))) || any(v <= 0))
    stop(gettext("Robust covariance requires a converged, full-rank model with positive weights and residual degrees of freedom."))
  bread <- solve(crossprod(x, x * (w * dmu^2 / v)))
  score <- x * (w * (y - mu) * dmu / v)
  correction <- 1
  if (method == "cluster") {
    cluster <- .glmOption(options, "glmCluster", "")
    data <- .glmAlignedData(fit, dataset)
    if (!nzchar(cluster) || !cluster %in% names(data) || anyNA(data[[cluster]]))
      stop(gettext("Choose a complete cluster variable."))
    score <- rowsum(score, group = data[[cluster]], reorder = FALSE)
    g <- nrow(score)
    if (g < 2L) stop(gettext("At least two independent clusters are required."))
    correction <- g / (g - 1) * (n - 1) / (n - p)
  } else if (method == "HC1") {
    correction <- n / (n - p)
  } else if (method %in% c("HC2", "HC3", "HC4")) {
    h <- stats::hatvalues(fit)
    if (any(!is.finite(h)) || any(h >= 1 - 1e-10)) stop(gettext("Leverage is too high for the selected covariance estimator."))
    exponent <- switch(method, HC2 = 1, HC3 = 2, HC4 = pmin(4, h / mean(h)))
    score <- score / (1 - h)^(exponent / 2)
  } else if (method != "HC0") stop(gettext("Unknown covariance estimator."))
  out <- correction * bread %*% crossprod(score) %*% bread
  dimnames(out) <- list(colnames(x), colnames(x))
  out
}

.glmCovarianceNote <- function(options) {
  method <- .glmOption(options, "glmCovariance", "model")
  if (method == "multiCluster") {
    gettext("Multi-dimensional cluster-robust HC1 covariance; asymptotic Wald inference. Few clusters can be unreliable.")
  } else if (method == "cluster") {
    gettext("Cluster-robust covariance; asymptotic Wald inference. Few clusters can be unreliable.")
  } else if (method != "model") gettextf("%s covariance; asymptotic Wald inference.", method) else gettext("Model-based covariance.")
}

.glmAddCovariance <- function(args, fit, dataset, options) {
  if (.glmOption(options, "glmCovariance", "model") != "model") {
    args$vcov. <- .glmCovarianceMatrix(fit, dataset, options)
    args$df <- Inf
  }
  args
}

.glmNormFamily <- function(fit) {
  fam <- stats::family(fit)$family
  if (fam == "Gamma") "gamma" else if (fam == "inverse.gaussian") "inverseGaussian" else fam
}

.glmDistributionValidate <- function(fam, mu, phi, w) {
  if (!fam %in% c("gaussian", "gamma", "inverseGaussian", "poisson", "binomial", "bernoulli") ||
      !length(mu) || !length(phi) || !length(w) || any(!is.finite(c(mu, phi, w))) || any(phi <= 0) || any(w <= 0)) stop(gettext("Invalid conditional distribution parameters."))
  if (fam %in% c("gamma", "inverseGaussian") && any(mu <= 0) || fam == "poisson" && any(mu < 0) ||
      fam %in% c("binomial", "bernoulli") && (any(mu < 0 | mu > 1) || any(w != round(w))))
    stop(gettext("Predictions or trial sizes are outside the distribution support."))
}

# Binomial functions use counts, not proportions. Continuous weights are precision weights.
.glmNormDistribution <- function(fam, mu, phi = 1, w = 1, y = NULL, prob = NULL, what = "cdf") {
  .glmDistributionValidate(fam, mu, phi, w)
  if (fam %in% c("bernoulli", "poisson") && any(w != 1)) stop(gettext("Weighted Bernoulli and Poisson distributions require a defined weight interpretation."))
  if (fam == "bernoulli") { fam <- "binomial"; w <- 1 }
  if (what == "quantile") return(switch(fam,
    gaussian = stats::qnorm(prob, mu, sqrt(phi / w)),
    gamma = stats::qgamma(prob, shape = w / phi, scale = mu * phi / w),
    inverseGaussian = statmod::qinvgauss(prob, mean = mu, dispersion = phi / w),
    poisson = stats::qpois(prob, mu), binomial = stats::qbinom(prob, w, mu)))
  if (what == "cdf") return(switch(fam,
    gaussian = stats::pnorm(y, mu, sqrt(phi / w)),
    gamma = stats::pgamma(y, shape = w / phi, scale = mu * phi / w),
    inverseGaussian = statmod::pinvgauss(y, mean = mu, dispersion = phi / w),
    poisson = stats::ppois(y, mu), binomial = stats::pbinom(y, w, mu)))
  if (what == "logdensity") return(switch(fam,
    gaussian = stats::dnorm(y, mu, sqrt(phi / w), log = TRUE),
    gamma = stats::dgamma(y, shape = w / phi, scale = mu * phi / w, log = TRUE),
    inverseGaussian = statmod::dinvgauss(y, mean = mu, dispersion = phi / w, log = TRUE),
    poisson = stats::dpois(y, mu, log = TRUE), binomial = stats::dbinom(y, w, mu, log = TRUE)))
  stop(gettext("Unknown distribution operation."))
}

.glmNormDesign <- function(fit, newdata) {
  x <- stats::model.matrix(stats::delete.response(stats::terms(fit)), newdata,
                           contrasts.arg = fit$contrasts, xlev = fit$xlevels)
  beta <- stats::coef(fit)
  if (any(!is.finite(beta)) || !all(names(beta) %in% colnames(x)) || nrow(x) != nrow(newdata))
    stop(gettext("New profiles require a full-rank fitted design and complete predictors."))
  x[, names(beta), drop = FALSE]
}

.glmNormProfile <- function(fit, dataset, vars) {
  data <- .glmAlignedData(fit, dataset)
  if (!all(vars %in% names(data))) stop(gettext("The predictor profile could not be constructed."))
  out <- data[1L, vars, drop = FALSE]
  for (v in vars) {
    if (is.factor(data[[v]]) || !is.null(fit$xlevels[[v]])) {
      lev <- if (!is.null(fit$xlevels[[v]])) fit$xlevels[[v]] else levels(data[[v]])
      out[[v]] <- factor(lev[1L], levels = lev, ordered = is.ordered(data[[v]]))
    } else if (is.numeric(data[[v]])) out[[v]] <- mean(data[[v]])
    else stop(gettext("Unsupported predictor type."))
  }
  out
}

.glmParseList <- function(text) {
  if (!nzchar(trimws(text))) return(character())
  trimws(strsplit(text, ";", fixed = TRUE)[[1L]])
}

.glmNormSetValues <- function(profile, values) {
  if (length(values) != ncol(profile)) stop(gettext("Enter one value for every predictor in the indicated order."))
  for (i in seq_along(values)) {
    if (is.factor(profile[[i]])) {
      if (!values[i] %in% levels(profile[[i]])) stop(gettextf("Unknown level: %s.", values[i]))
      profile[[i]][1L] <- values[i]
    } else {
      val <- suppressWarnings(as.numeric(values[i]))
      if (!is.finite(val)) stop(gettext("Continuous predictors must be finite numbers."))
      profile[[i]][1L] <- val
    }
  }
  profile
}

# Joint ML for the same continuous family; no new response family.
# The auxiliary log-dispersion model uses additive predictors and an intercept.
.glmDispersionDesign <- function(data, vars, contrasts = NULL) {
  f <- if (length(vars)) stats::reformulate(paste0("`", vars, "`")) else ~1
  stats::model.matrix(f, data, contrasts.arg = contrasts)
}

.glmDispersionML <- function(fit, dataset, vars) {
  fam <- .glmNormFamily(fit)
  if (!fam %in% c("gaussian", "gamma", "inverseGaussian")) stop(gettext("Variable dispersion is available for the three continuous families."))
  data <- .glmAlignedData(fit, dataset); x <- stats::model.matrix(fit); y <- fit$y
  w <- fit$prior.weights; off <- if (is.null(fit$offset)) rep(0, length(y)) else fit$offset
  if (!isTRUE(fit$converged) || any(!is.finite(stats::coef(fit))) || any(w <= 0) || anyNA(data[, vars, drop = FALSE]))
    stop(gettext("A converged full-rank model with positive weights and complete dispersion predictors is required."))
  contr <- fit$contrasts[intersect(names(fit$contrasts), vars)]
  z <- .glmDispersionDesign(data, vars, contr)
  full <- .glmJointFitMatrices(x, z, y, w, off, fit$family, fam, stats::coef(fit), summary(fit)$dispersion, compare = TRUE)
  full$vars <- vars; full$contrasts <- contr
  full
}

.glmJointFitMatrices <- function(x, z, y, w, off, family, fam, beta0, phi0, compare = FALSE) {
  p <- ncol(x); q <- ncol(z)
  if (qr(x)$rank != p || qr(z)$rank != q || length(y) <= p + q) stop(gettext("The joint model requires a full-rank dispersion design and enough observations."))
  # Internal column scaling improves optimisation without changing the model.
  xscale <- sqrt(colMeans(x^2)); xs <- sweep(x, 2L, xscale, "/")
  if (any(!is.finite(beta0)) || any(!is.finite(xscale) | xscale <= 0) || !is.finite(phi0) || phi0 <= 0)
    stop(gettext("The initial model has invalid dispersion or design columns."))
  fitOne <- function(zmat) {
    k <- ncol(zmat)
    zscale <- sqrt(colMeans(zmat^2)); zs <- sweep(zmat, 2L, zscale, "/")
    if (any(!is.finite(zscale) | zscale <= 0)) stop(gettext("Invalid dispersion design columns."))
    scales <- c(xscale, zscale)
    fun <- function(theta) {
      eta <- drop(xs %*% theta[seq_len(p)]) + off
      mu <- family$linkinv(eta)
      logphi <- drop(zs %*% theta[p + seq_len(k)])
      if (any(!is.finite(c(eta, logphi))) || any(abs(logphi) > 50) || !family$valideta(eta) || !family$validmu(mu)) return(1e100)
      ll <- tryCatch(.glmNormDistribution(fam, mu, exp(logphi), w, y = y, what = "logdensity"), error = function(e) NA_real_)
      if (any(!is.finite(ll))) 1e100 else -sum(ll)
    }
    start <- c(beta0, log(phi0), rep(0, k - 1L)) * scales
    out <- stats::optim(start, fun, method = "BFGS", control = list(maxit = 2000, reltol = 1e-10), hessian = TRUE)
    if (out$convergence != 0L || !is.finite(out$value) || out$value >= 1e99) stop(gettext("Joint maximum likelihood did not converge."))
    H <- (out$hessian + t(out$hessian)) / 2
    vc <- tryCatch(chol2inv(chol(H)), error = function(e) NULL)
    if (is.null(vc) || any(!is.finite(vc))) stop(gettext("The joint likelihood Hessian is not positive definite."))
    par <- out$par / scales; vc <- vc / outer(scales, scales)
    list(beta = setNames(par[seq_len(p)], colnames(x)), gamma = setNames(par[p + seq_len(k)], colnames(zmat)),
         vcov = vc, logLik = -out$value, aic = 2 * (p + k + out$value))
  }
  full <- fitOne(z)
  if (compare) {
    null <- if (q == 1L) full else fitOne(matrix(1, nrow(x), 1L, dimnames = list(NULL, "(Intercept)")))
    if (full$logLik < null$logLik - 1e-5) stop(gettext("The dispersion model failed to improve the nested likelihood; check convergence."))
    full$null <- null
  }
  full
}

.glmDispersionVars <- function(fit, dataset, options) {
  requested <- unique(as.character(unlist(options[["glmDispersionPredictors"]])))
  candidates <- unique(c(unlist(options[["covariates"]]), unlist(options[["factors"]])))
  if (!length(requested) || !all(requested %in% candidates)) stop(gettext("Select one or more predictors for the dispersion model."))
  requested
}

.glmNormPredictions <- function(fit, data, offset, dispersion = NULL) {
  if (!isTRUE(fit$converged)) stop(gettext("The GLM did not converge."))
  x <- .glmNormDesign(fit, data)
  beta <- if (is.null(dispersion)) stats::coef(fit) else dispersion$beta
  eta <- drop(x %*% beta) + offset
  mu <- fit$family$linkinv(eta)
  if (any(!is.finite(c(eta, mu))) || !fit$family$valideta(eta) || !fit$family$validmu(mu) ||
      (fit$family$link == "sqrt" && any(eta < 0))) stop(gettext("Predictions are outside the valid link or mean domain."))
  fam <- .glmNormFamily(fit)
  phi <- if (fam %in% c("binomial", "poisson")) rep(1, length(mu)) else rep(summary(fit)$dispersion, length(mu))
  if (!is.null(dispersion)) {
    z <- .glmDispersionDesign(data, dispersion$vars, dispersion$contrasts)
    if (!all(names(dispersion$gamma) %in% colnames(z))) stop(gettext("Dispersion design could not be reconstructed."))
    phi <- exp(drop(z[, names(dispersion$gamma), drop = FALSE] %*% dispersion$gamma))
  }
  list(mu = mu, phi = phi)
}

.glmNewTable <- function(jaspResults, key, title, position, options) {
  tab <- createJaspTable(title); tab$position <- position; tab$showSpecifiedColumnsOnly <- TRUE
  tab$dependOn(optionsFromObject = jaspResults[["modelSummary"]], options = options)
  jaspResults[[key]] <- tab
  tab
}

.glmAddData <- function(tab, data, titles = names(data), pcols = character()) {
  for (i in seq_along(data)) tab$addColumnInfo(name = names(data)[i], title = titles[i], type =
    if (names(data)[i] %in% pcols) "pvalue" else if (is.numeric(data[[i]])) "number" else "string")
  tab$setData(data)
}

.glmDispersionModelOutput <- function(jaspResults, fit, dataset, options) {
  keys <- c("glmVariableDispersion", "glmDispersionPredictors")
  if (!isTRUE(options[["glmVariableDispersion"]])) return(NULL)
  # Store the fit once; state inherits the dependency of the model output.
  if (!is.null(jaspResults[["variableDispersionOutput"]]) && !is.null(jaspResults[["variableDispersionOutput"]][["state"]]))
    return(jaspResults[["variableDispersionOutput"]][["state"]]$object)
  box <- createJaspContainer(gettext("Variable Dispersion Model")); box$position <- 11
  box$dependOn(optionsFromObject = jaspResults[["modelSummary"]], options = keys)
  jaspResults[["variableDispersionOutput"]] <- box
  state <- createJaspState(); box[["state"]] <- state
  tab <- createJaspTable(gettext("Joint Maximum Likelihood")); tab$position <- 1; box[["coefficients"]] <- tab
  ans <- tryCatch(.glmDispersionML(fit, dataset, .glmDispersionVars(fit, dataset, options)), error = function(e) e)
  if (inherits(ans, "error")) { tab$setError(conditionMessage(ans)); state$object <- list(error = conditionMessage(ans)); return(state$object) }
  theta <- c(ans$beta, ans$gamma); se <- sqrt(diag(ans$vcov))
  .glmAddData(tab, data.frame(component = rep(c(gettext("Mean"), gettext("Log dispersion")), c(length(ans$beta), length(ans$gamma))),
    parameter = jaspBase::decodeColNames(names(theta)), estimate = unname(theta), se = unname(se),
    lower = unname(theta - 1.96 * se), upper = unname(theta + 1.96 * se), p = unname(2 * stats::pnorm(-abs(theta / se)))),
    c(gettext("Component"), gettext("Parameter"), gettext("Estimate"), gettext("SE"), gettext("95% CI lower"), gettext("95% CI upper"), gettext("p")), "p")
  tab$addFootnote(gettext("Model-based joint likelihood inference. Dispersion uses a log link."))
  if (any(fit$prior.weights != 1)) tab$addFootnote(gettext("Prior weights interpreted as precision weights."))
  compare <- createJaspTable(gettext("Dispersion Model Comparison")); compare$position <- 2; box[["comparison"]] <- compare
  df <- length(ans$gamma) - 1L; lr <- max(0, 2 * (ans$logLik - ans$null$logLik))
  .glmAddData(compare, data.frame(model = c(gettext("Constant dispersion"), gettext("Variable dispersion")),
    logLik = c(ans$null$logLik, ans$logLik), AIC = c(ans$null$aic, ans$aic), LR = c(NA_real_, lr), df = c(NA_real_, df),
    p = c(NA_real_, if (df > 0) stats::pchisq(lr, df, lower.tail = FALSE) else NA_real_)),
    c(gettext("Model"), "Log likelihood", "AIC", "LR", "df", "p"), "p")
  state$object <- ans
  ans
}

.glmNormWeight <- function(fam, options, prefix) {
  if (fam == "binomial" && options[["family"]] == "binomial") .glmOption(options, paste0(prefix, "Trials"), 1L)
  else if (fam %in% c("gaussian", "gamma", "inverseGaussian")) .glmOption(options, paste0(prefix, "Weight"), 1)
  else 1
}

.glmNormCheckScore <- function(fam, y, w) {
  if (!is.finite(y) || (fam %in% c("gamma", "inverseGaussian") && y <= 0) ||
      (fam %in% c("poisson", "binomial", "bernoulli") && (y < 0 || y != round(y))) ||
      (fam %in% c("binomial", "bernoulli") && y > w)) stop(gettext("Observed score is outside the distribution support."))
}

# One user-defined location/scale transformation for all normative outputs.
.glmScoreScale <- function(options) {
  m <- .glmOption(options, "glmStandardMean", 100)
  s <- .glmOption(options, "glmStandardSD", 15)
  if (!is.numeric(m) || !is.numeric(s) || length(m) != 1L || length(s) != 1L ||
      !is.finite(m) || !is.finite(s) || s <= 0)
    stop(gettext("The standard score requires a finite target mean and a strictly positive finite target SD."))
  c(mean = m, sd = s)
}

.glmStandardScore <- function(z, scale) unname(scale[["mean"]]) + unname(scale[["sd"]]) * z

.glmNormSummary <- function(fam, y, mu, phi, w) {
  .glmNormCheckScore(fam, y, w)
  discrete <- fam %in% c("binomial", "bernoulli", "poisson")
  cdf <- .glmNormDistribution(fam, mu, phi, w, y = y)
  mid <- if (discrete) max(0, min(1, cdf - .5 * exp(.glmNormDistribution(fam, mu, phi, w, y = y, what = "logdensity")))) else NA_real_
  m <- if (fam %in% c("binomial", "bernoulli")) w * mu else mu
  sd <- sqrt(switch(fam, gaussian = phi / w, gamma = phi * mu^2 / w,
    inverseGaussian = phi * mu^3 / w, poisson = mu, binomial = w * mu * (1-mu), bernoulli = mu * (1-mu)))
  c(mean = m, sd = sd, percentile = 100 * cdf, mid = 100 * mid, z = stats::qnorm(if (discrete) mid else cdf))
}

.glmNormModel <- function(options, dispersion) {
  if (!isTRUE(options[["glmVariableDispersion"]]) || !isTRUE(.glmOption(options, "glmUseVariableDispersion", TRUE))) return(NULL)
  if (is.null(dispersion) || !is.null(dispersion$error)) stop(gettext("The requested variable dispersion model is unavailable."))
  dispersion
}

.glmIndividualOutput <- function(jaspResults, fit, dataset, options, dispersion) {
  if (!isTRUE(options[["glmIndividualNorm"]]) || !is.null(jaspResults[["individualNorm"]])) return()
  keys <- c("glmIndividualNorm", "glmNormValues", "glmNormScore", "glmNormTrials", "glmNormWeight", "glmNormOffset",
            "glmVariableDispersion", "glmDispersionPredictors", "glmUseVariableDispersion", "glmNormStandard", "glmStandardMean", "glmStandardSD", .glmIndividualCIOptions())
  box <- createJaspContainer(gettext("Individual Normative Assessment")); box$position <- 12
  box$dependOn(optionsFromObject = jaspResults[["modelSummary"]], options = keys); jaspResults[["individualNorm"]] <- box
  input <- createJaspTable(gettext("Predictor Input Order")); input$position <- 1; box[["input"]] <- input
  result <- createJaspTable(gettext("Conditional Score")); result$position <- 2; box[["score"]] <- result
  tryCatch({
    dm <- .glmNormModel(options, dispersion)
    vars <- unique(c(.glmModelVariables(fit), dm$vars))
    profile <- .glmNormProfile(fit, dataset, vars)
    if (length(vars)) .glmAddData(input, data.frame(order = seq_along(vars), predictor = jaspBase::decodeColNames(vars),
      example = vapply(profile, function(v) as.character(v[1L]), character(1)),
      levels = vapply(profile, function(v) if (is.factor(v)) paste(levels(v), collapse = "; ") else gettext("Numeric"), character(1))),
      c(gettext("Order"), gettext("Predictor"), gettext("Example value"), gettext("Allowed levels")))
    text <- .glmOption(options, "glmNormValues", "")
    if (length(vars) && !nzchar(trimws(text))) return()
    profile <- .glmNormSetValues(profile, .glmParseList(text))
    fam <- .glmNormFamily(fit)
    if (options[["family"]] == "bernoulli") fam <- "bernoulli"
    if (fam %in% c("bernoulli", "poisson") && any(fit$prior.weights != 1)) stop(gettext("Norms require unit-weight Bernoulli or Poisson data."))
    w <- .glmNormWeight(fam, options, "glmNorm")
    off <- if (is.null(fit$offset)) 0 else .glmOption(options, "glmNormOffset", 0)
    pred <- .glmNormPredictions(fit, profile, off, dm)
    y <- .glmOption(options, "glmNormScore", 0)
    ans <- .glmNormSummary(fam, y, pred$mu, pred$phi, w)
    labels <- c(gettext("Conditional mean"), gettext("Conditional SD"), gettext("Percentile"), gettext("Mid-percentile"), gettext("Normal-equivalent z"))
    keep <- if (fam %in% c("poisson", "binomial", "bernoulli")) seq_along(ans) else c(1:3, 5)
    values <- ans[keep]; labels <- labels[keep]
    if (isTRUE(.glmOption(options, "glmNormStandard", TRUE))) {
      scale <- .glmScoreScale(options)
      values <- c(values, standard = .glmStandardScore(ans[["z"]], scale))
      labels <- c(labels, gettext("Standard score"))
      result$addFootnote(gettextf("Standard score: target mean %1$s, SD %2$s.", scale[["mean"]], scale[["sd"]]))
    }
    results <- data.frame(quantity = labels, value = unname(values))
    if (isTRUE(options[["glmIndividualCI"]])) {
      level <- .glmOption(options, "glmIndividualCILevel", .95)
      delta <- identical(.glmOption(options, "glmIndividualCIMethod", "delta"), "delta")
      if (delta) bounds <- .glmDeltaIndividual(fit, profile, off, w, y, fam, dm, level)
      else {
        boot <- .glmCachedBootstrap(jaspResults, fit, dataset, fam, dm,
          .glmOption(options, "glmIndividualCISimulations", 199L), .glmOption(options, "glmIndividualCISeed", 42L))
        bounds <- .glmIndividualBounds(fit, profile, off, w, y, fam, dm, boot, level)
      }
      if ("standard" %in% names(values)) bounds[, "standard"] <- .glmStandardScore(bounds[, "z"], scale)
      results$lower <- unname(bounds[1L, names(values)]); results$upper <- unname(bounds[2L, names(values)])
      .glmAddData(result, results, c(gettext("Quantity"), gettext("Value"), gettext("CI lower"), gettext("CI upper")))
      result$addFootnote(if (delta) gettext("Model-based delta CI; normal-score transformation for centiles.") else gettextf("%1$s%% model-based bootstrap CI; %2$s/%3$s refits.", 100*level, length(boot$fits), boot$requested))
    } else .glmAddData(result, results, c(gettext("Quantity"), gettext("Value")))
    if (isTRUE(options[["glmIndividualCI"]])) result$addFootnote(gettext("CI assumes the fitted distribution and independent observations."))
    result$addFootnote(if (is.null(dm)) gettext("Classical GLM; plug-in point estimates.") else gettext("Variable dispersion model; plug-in point estimates."))
    result$addFootnote(gettext("Lower-tail percentile; high values indicate high scores, not necessarily better performance."))
    data <- .glmAlignedData(fit, dataset)
    extrapolation <- any(vapply(vars, function(v) is.numeric(profile[[v]]) &&
      (profile[[v]][1L] < min(data[[v]]) || profile[[v]][1L] > max(data[[v]])), logical(1)))
    if (extrapolation) result$addFootnote(gettext("The profile includes extrapolation."))
    if (fam %in% c("binomial", "bernoulli")) result$addFootnote(gettext("Score and mean are success counts."))
    if (fam %in% c("poisson", "binomial", "bernoulli")) result$addFootnote(gettext("Normal-equivalent z uses the mid-percentile."))
    if (!is.finite(ans["z"])) result$addFootnote(gettext("A percentile at 0 or 100 has an infinite normal-equivalent score."))
  }, error = function(e) result$setError(conditionMessage(e)))
}

.glmFillPercentilePlot <- function(model, dataset, options, dispersion = NULL, boot = NULL) {
  if (inherits(boot, "error")) stop(conditionMessage(boot))
  dm <- .glmNormModel(options, dispersion)
  x <- .glmOption(options, "glmPlotX", "")
  colour <- .glmOption(options, "glmPlotGroup", "")
  line <- .glmOption(options, "glmPlotLine", "")
  facet <- .glmOption(options, "glmPlotFacet", "")
  selected <- c(x, colour, line, facet); selected <- selected[nzchar(selected)]
  vars <- unique(c(.glmModelVariables(model), dm$vars))
  if (!nzchar(x) || anyDuplicated(selected) || !all(selected %in% vars)) stop(gettext("Select distinct predictors included in the fitted model."))
  data <- .glmAlignedData(model, dataset)
  profile <- .glmNormProfile(model, dataset, vars)
  continuous <- is.numeric(profile[[x]])
  xlim <- if (continuous && isTRUE(options[["glmPlotXLimits"]])) c(options[["glmPlotXMin"]], options[["glmPlotXMax"]]) else NULL
  ylim <- if (isTRUE(options[["glmPlotYLimits"]])) c(options[["glmPlotYMin"]], options[["glmPlotYMax"]]) else NULL
  if ((!is.null(xlim) && (!all(is.finite(xlim)) || diff(xlim) <= 0)) || (!is.null(ylim) && (!all(is.finite(ylim)) || diff(ylim) <= 0)))
    stop(gettext("Axis minima must be smaller than axis maxima."))
  grid <- lapply(profile, function(v) v[1L])
  for (v in selected) {
    if (is.factor(profile[[v]])) grid[[v]] <- levels(profile[[v]])
    else if (v == x) {
      limits <- if (is.null(xlim)) range(data[[x]]) else xlim
      grid[[x]] <- seq(limits[1L], limits[2L], length.out = 101L)
    } else stop(gettext("Colour, line type and panels require categorical predictors."))
  }
  if (prod(lengths(grid)) > 20000L) stop(gettext("The selected grid is too large."))
  grid <- expand.grid(grid, KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)
  for (v in vars) if (is.factor(profile[[v]])) grid[[v]] <- factor(grid[[v]], levels = levels(profile[[v]]), ordered = is.ordered(profile[[v]]))
  off <- if (is.null(model$offset)) 0 else mean(model$offset)
  pred <- .glmNormPredictions(model, grid, off, dm)
  fam <- if (options[["family"]] == "bernoulli") "bernoulli" else .glmNormFamily(model)
  if (fam %in% c("poisson", "bernoulli") && any(model$prior.weights != 1)) stop(gettext("Norms require unit-weight Poisson or Bernoulli data."))
  w <- .glmNormWeight(fam, options, "glmPercentile")
  raw <- suppressWarnings(as.numeric(.glmParseList(.glmOption(options, "glmPercentileLevels", "5;10;25;50;75;90;95"))))
  if (!length(raw) || length(raw) > 20L || any(!is.finite(raw) | raw <= 0 | raw >= 100)) stop(gettext("Enter 1 to 20 percentiles strictly between 0 and 100."))
  probs <- sort(unique(raw)) / 100
  addGroups <- function(d, source) {
    get <- function(v) if (nzchar(v)) factor(source[[v]], levels = levels(profile[[v]])) else factor(rep("All", nrow(source)))
    d$colourGroup <- get(colour); d$lineGroup <- get(line); d$panel <- get(facet)
    d
  }
  rows <- lapply(probs, function(pr) {
    val <- .glmNormDistribution(fam, pred$mu, pred$phi, w, prob = pr, what = "quantile")
    if (fam == "binomial") val <- val / w
    addGroups(data.frame(x = grid[[x]], y = val, percentile = paste0("P", format(100 * pr, trim = TRUE))), grid)
  })
  pd <- do.call(rbind, rows)
  bandNote <- ""
  if (isTRUE(options[["glmPercentileCI"]])) {
    delta <- identical(.glmOption(options, "glmPercentileCIMethod", "delta"), "delta") && !fam %in% c("poisson", "binomial", "bernoulli")
    bands <- if (delta) .glmDeltaQuantiles(model, grid, off, w, probs, fam, dm,
      .glmOption(options, "glmPercentileCILevel", .95)) else .glmPercentileBootstrap(model, dataset, grid, off, w, probs, fam, dm,
      B = .glmOption(options, "glmPercentileCISimulations", 199L),
      level = .glmOption(options, "glmPercentileCILevel", .95), seed = .glmOption(options, "glmPercentileCISeed", 42L), boot = boot)
    pd$lower <- bands$lower; pd$upper <- bands$upper
    bandNote <- if (delta) gettextf("%s%% pointwise model-based delta CI.", 100*.glmOption(options, "glmPercentileCILevel", .95)) else gettextf("%1$s%% pointwise model-based bootstrap CI; %2$s/%3$s refits.", 100*.glmOption(options, "glmPercentileCILevel", .95), bands$valid, bands$requested)
  }
  pd$percentile <- factor(pd$percentile, levels = unique(pd$percentile))
  pd$group <- interaction(pd$colourGroup, pd$lineGroup, pd$percentile, drop = TRUE)
  if (nzchar(line) && nlevels(pd$lineGroup) > 6L) stop(gettext("Line types support up to six levels."))
  p <- ggplot2::ggplot(pd, ggplot2::aes(x = x, y = y, group = group))
  if (nzchar(colour)) p <- p + ggplot2::aes(colour = colourGroup)
  if (nzchar(line)) p <- p + ggplot2::aes(linetype = lineGroup)
  if (!nzchar(colour)) p <- p + ggplot2::aes(colour = percentile)
  if (isTRUE(options[["glmPercentileCI"]])) {
    if (continuous) {
      bandMap <- if (nzchar(colour)) ggplot2::aes(x = x, ymin = lower, ymax = upper, group = group, fill = colourGroup) else
        ggplot2::aes(x = x, ymin = lower, ymax = upper, group = group, fill = percentile)
      bandData <- pd
      if (fam %in% c("binomial", "bernoulli", "poisson")) {
        bandData <- do.call(rbind, lapply(split(pd, interaction(pd$panel, pd$group, drop = TRUE)), function(v) {
          v <- v[order(v$x), , drop = FALSE]; n <- nrow(v)
          if (n <= 1L) return(v)
          xx <- c(rbind(v$x[-n], v$x[-1L]), v$x[n])
          v <- v[c(rep(seq_len(n-1L), each = 2L), n), , drop = FALSE]; v$x <- xx; v
        }))
      }
      p <- p + ggplot2::geom_ribbon(data = bandData, mapping = bandMap, inherit.aes = FALSE, alpha = .glmOption(options, "glmBandAlpha", .16), colour = NA, show.legend = FALSE)
    } else p <- p + ggplot2::geom_errorbar(ggplot2::aes(ymin = lower, ymax = upper), width = .12)
  }
  if (isTRUE(options[["glmPlotObservations"]])) {
    yy <- model$y
    obs <- addGroups(data.frame(x = data[[x]], y = yy), data)
    # Grouped-binomial observations are proportions; curve uses the selected trial size.
    obsMap <- ggplot2::aes(x = x, y = y)
    if (nzchar(colour)) obsMap$colour <- ggplot2::aes(colour = colourGroup)$colour
    p <- p + ggplot2::geom_point(data = obs, mapping = obsMap, inherit.aes = FALSE,
      alpha = .glmOption(options, "glmPointAlpha", .35), size = .glmOption(options, "glmPointSize", 1.5), show.legend = FALSE, position = ggplot2::position_jitter(
        width = .glmOption(options, "glmPlotJitterX", 0), height = .glmOption(options, "glmPlotJitterY", 0), seed = 1))
  }
  if (continuous && fam %in% c("binomial", "bernoulli", "poisson")) p <- p + ggplot2::geom_step(linewidth = .glmOption(options, "glmLineWidth", .9))
  else p <- p + ggplot2::geom_line(linewidth = .glmOption(options, "glmLineWidth", .9))
  if (!continuous) p <- p + ggplot2::geom_point(size = .glmOption(options, "glmEstimateSize", 2.5))
  if (nzchar(facet)) p <- p + ggplot2::facet_wrap(~panel)
  if (nzchar(colour)) {
    # Label at the rightmost x within each panel/curve; overlap is intentionally suppressed.
    key <- interaction(pd$panel, pd$group, drop = TRUE)
    labels <- pd[unlist(lapply(split(seq_len(nrow(pd)), key), function(i) i[which.max(as.numeric(pd$x[i]))])), , drop = FALSE]
    p <- p + ggplot2::geom_text(data = labels, mapping = ggplot2::aes(label = percentile), hjust = 1, vjust = -.35, check_overlap = TRUE, show.legend = FALSE, size = 3)
  }
  subtitle <- if (is.null(dm)) gettext("Classical GLM; conditional plug-in quantiles.") else gettext("Variable dispersion model; conditional plug-in quantiles.")
  subtitle <- paste(subtitle, gettext("Other factors at reference levels; covariates at means."), bandNote)
  if (fam == "binomial") subtitle <- paste(subtitle, gettextf("Proportions; %s trials per prediction.", w))
  if (!is.null(model$offset)) subtitle <- paste(subtitle, gettext("Offset held at mean."))
  if (continuous && !is.null(xlim) && (xlim[1L] < min(data[[x]]) || xlim[2L] > max(data[[x]]))) subtitle <- paste(subtitle, gettext("Extrapolation."))
  p <- p + ggplot2::labs(x = jaspBase::decodeColNames(x), y = jaspBase::decodeColNames(options[["dependent"]]),
      colour = if (nzchar(colour)) jaspBase::decodeColNames(colour) else gettext("Percentile"),
      linetype = if (nzchar(line)) jaspBase::decodeColNames(line) else NULL, subtitle = subtitle)
  .glmStylePlot(p, options, continuous, xlim, ylim, if (nzchar(colour)) nlevels(pd$colourGroup) else nlevels(pd$percentile))
}

.glmPercentilePlotOutput <- function(jaspResults, fit, dataset, options, dispersion) {
  if (!isTRUE(options[["glmPercentilePlot"]]) || !nzchar(.glmOption(options, "glmPlotX", "")) || !is.null(jaspResults[["percentilePlot"]])) return()
  box <- createJaspContainer(gettext("Conditional Percentile Curves")); box$position <- 13
  box$dependOn(optionsFromObject = jaspResults[["modelSummary"]], options = c(
    "glmPercentilePlot", "glmPercentileLevels", "glmPercentileTrials", "glmPercentileWeight", "glmPercentileCIMethod", "glmPercentileCI", "glmPercentileCILevel", "glmPercentileCISimulations", "glmPercentileCISeed", "glmPlotX", "glmPlotGroup", "glmPlotLine", "glmPlotFacet",
    "glmPlotObservations", "glmPlotJitterX", "glmPlotJitterY", "glmPlotLegend", "glmPlotXLimits", "glmPlotXMin", "glmPlotXMax", "glmPlotYLimits", "glmPlotYMin", "glmPlotYMax",
    "glmVariableDispersion", "glmDispersionPredictors", "glmUseVariableDispersion", .glmPlotThemeOptions()))
  jaspResults[["percentilePlot"]] <- box
  .glmCreatePlotPlaceholder(box, index = "plot", title = gettext("Conditional Quantiles"))
  boot <- if (isTRUE(options[["glmPercentileCI"]])) tryCatch({
    dm <- .glmNormModel(options, dispersion)
    fam <- if (options[["family"]] == "bernoulli") "bernoulli" else .glmNormFamily(fit)
    if (identical(.glmOption(options, "glmPercentileCIMethod", "delta"), "delta") && !fam %in% c("poisson", "binomial", "bernoulli")) NULL else .glmCachedBootstrap(jaspResults, fit, dataset, fam, dm, .glmOption(options, "glmPercentileCISimulations", 199L), .glmOption(options, "glmPercentileCISeed", 42L))
  }, error = function(e) e) else NULL
  .glmInsertPlot(box[["plot"]], .glmFillPercentilePlot, model = fit, dataset = dataset, options = options, dispersion = dispersion, boot = boot)
}

# Standardisation over observed profiles, not over an emmeans reference grid.
.glmPopulationEffects <- function(fit, dataset, options) {
  var <- .glmOption(options, "glmAMEVar", "")
  data <- .glmAlignedData(fit, dataset)
  if (!var %in% .glmModelVariables(fit)) stop(gettext("Choose a predictor included in the fitted model."))
  if (!isTRUE(fit$converged) || any(!is.finite(stats::coef(fit))) || any(fit$prior.weights <= 0)) stop(gettext("Average effects require a converged, full-rank model with positive weights."))
  beta <- stats::coef(fit); vc <- .glmCovarianceMatrix(fit, dataset, options)
  original <- data
  target <- .glmOption(options, "glmAMETarget", "observed")
  off <- if (is.null(fit$offset)) rep(0, nrow(data)) else fit$offset
  if (target %in% c("reference", "individual")) {
    vars <- .glmModelVariables(fit)
    data <- .glmNormProfile(fit, dataset, vars)
    if (target == "individual") {
      if (isTRUE(options[["glmVariableDispersion"]]) && isTRUE(.glmOption(options, "glmUseVariableDispersion", TRUE)))
        stop(gettext("Individual GLM effects require the classical GLM profile. Disable use of the variable dispersion model in Normative Assessment."))
      data <- .glmNormSetValues(data, .glmParseList(.glmOption(options, "glmNormValues", "")))
    }
    off <- if (is.null(fit$offset)) 0 else if (target == "individual") .glmOption(options, "glmNormOffset", 0) else mean(fit$offset)
  }
  fam <- stats::family(fit)
  measure <- .glmOption(options, "glmAMEMeasure", "difference")
  finite <- isTRUE(options[["glmAMEFinite"]]); step <- .glmOption(options, "glmAMEStep", 1)
  if (!is.finite(step) || step <= 0) stop(gettext("The predictor change must be positive."))
  isFactor <- !is.null(fit$xlevels[[var]]) || is.factor(data[[var]])
  if (!isFactor && !is.numeric(data[[var]])) stop(gettext("Choose a numeric or categorical predictor."))
  if (!isFactor && !finite && measure != "difference") stop(gettext("Ratios and relative changes require a finite predictor change."))
  calc <- function(a, b, divisor = 1) {
    xa <- .glmNormDesign(fit, a); xb <- .glmNormDesign(fit, b)
    summarise <- function(x) {
      eta <- drop(x %*% beta) + off; mu <- fam$linkinv(eta)
      if (!fam$valideta(eta) || !fam$validmu(mu) || any(!is.finite(mu))) stop(gettext("Some counterfactual predictions are outside the model domain."))
      list(mu = mean(mu), gradient = colMeans(x * fam$mu.eta(eta)))
    }
    aa <- summarise(xa); bb <- summarise(xb)
    if (measure == "difference") {
      estimate <- (aa$mu - bb$mu) / divisor
      grad <- (aa$gradient - bb$gradient) / divisor
    } else {
      if (aa$mu <= 0 || bb$mu <= 0) stop(gettext("Ratios require positive average predictions."))
      estimate <- aa$mu / bb$mu; grad <- (aa$gradient - estimate * bb$gradient) / bb$mu
      if (measure == "percent") { estimate <- 100 * (estimate - 1); grad <- 100 * grad }
    }
    se <- sqrt(max(0, drop(grad %*% vc %*% grad)))
    null <- if (measure == "ratio") 1 else 0
    ci <- .glmOption(options, "glmAMECI", .95); crit <- stats::qnorm((1 + ci) / 2)
    # Positive ratio intervals use a log-scale delta approximation.
    bounds <- if (measure == "ratio") exp(log(estimate) + c(-1, 1) * crit * se / estimate) else estimate + c(-1, 1) * crit * se
    stat <- if (se <= 0) NA_real_ else if (measure == "ratio") log(estimate) / (se / estimate) else (estimate - null) / se
    c(estimate = estimate, se = se, lower = bounds[1L], upper = bounds[2L], p = 2 * stats::pnorm(-abs(stat)))
  }
  if (isFactor) {
    lev <- if (!is.null(fit$xlevels[[var]])) fit$xlevels[[var]] else levels(data[[var]])
    pairs <- utils::combn(lev, 2, simplify = FALSE)
    if (length(pairs) > 100L) stop(gettext("Too many factor comparisons."))
    vals <- lapply(pairs, function(pair) {
      a <- b <- data; a[[var]] <- factor(pair[2L], levels = lev)[rep(1L, nrow(data))]; b[[var]] <- factor(pair[1L], levels = lev)[rep(1L, nrow(data))]
      calc(a, b)
    })
    labels <- vapply(pairs, function(v) paste(v[2L], "vs", v[1L]), character(1))
  } else {
    a <- b <- data
    if (finite) { a[[var]] <- a[[var]] + step; divisor <- 1; labels <- gettextf("Increase by %s", step) }
    else {
      h <- max(1e-6, stats::sd(original[[var]]) * 1e-5)
      a[[var]] <- a[[var]] + h / 2; b[[var]] <- b[[var]] - h / 2
      divisor <- h; labels <- gettext("Average slope")
    }
    vals <- list(calc(a, b, divisor))
  }
  out <- data.frame(contrast = labels, do.call(rbind, vals), check.names = FALSE, row.names = NULL)
  adj <- .glmOption(options, "marginalMeansPAdjustment", "none")
  # The pairwise Tukey procedure does not apply to arbitrary standardised predictions.
  if (!adj %in% stats::p.adjust.methods) adj <- "holm"
  out$p <- stats::p.adjust(out$p, method = adj)
  attr(out, "adjustment") <- adj
  attr(out, "target") <- target
  out
}

.glmAMEOutput <- function(jaspResults, fit, dataset, options) {
  if (!isTRUE(options[["glmAME"]]) || !nzchar(.glmOption(options, "glmAMEVar", "")) || !is.null(jaspResults[["populationEffects"]])) return()
  target <- .glmOption(options, "glmAMETarget", "observed")
  title <- if (target == "observed") gettext("Average Marginal Effects") else if (target == "reference") gettext("Effects at Reference Profile") else gettext("Effects at Individual Profile")
  tab <- .glmNewTable(jaspResults, "populationEffects", title, 14,
    c("glmAME", "glmAMEVar", "glmAMEMeasure", "glmAMEFinite", "glmAMEStep", "glmAMECI", "glmAMETarget", "glmNormValues", "glmNormOffset", "glmVariableDispersion", "glmUseVariableDispersion", "glmCovariance", "glmCluster", "glmClusters", "marginalMeansPAdjustment"))
  ans <- tryCatch(.glmPopulationEffects(fit, dataset, options), error = function(e) e)
  if (inherits(ans, "error")) { tab$setError(conditionMessage(ans)); return() }
  ci <- 100 * .glmOption(options, "glmAMECI", .95)
  .glmAddData(tab, ans, c(gettext("Contrast"), gettext("Estimate"), gettext("SE"), gettextf("%s%% CI lower", ci), gettextf("%s%% CI upper", ci), gettext("p")), "p")
  tab$addFootnote(if (target == "observed") gettext("Equal-weight standardisation over observed profiles; response scale.") else if (target == "reference") gettext("Reference factor levels and covariate means; response scale.") else gettext("Entered individual profile; response scale."))
  tab$addFootnote(.glmCovarianceNote(options))
  if (.glmOption(options, "glmCovariance", "model") == "model") tab$addFootnote(gettext("Asymptotic delta-method Wald inference."))
  tab$addFootnote(gettextf("Wald tests adjusted: %s. Intervals are pointwise.", attr(ans, "adjustment")))
  if (.glmOption(options, "glmAMEMeasure", "difference") != "difference") tab$addFootnote(gettext("Ratio of average predictions; not the average of individual ratios."))
}

# Predictive validation: every test fold is predicted by a training-only fit.
.glmTrainingFit <- function(d, train, y, fam, z = NULL) {
  x <- d$x[train, , drop = FALSE]; w <- d$w[train]; off <- d$offset[train]
  m <- suppressWarnings(stats::glm.fit(x = x, y = y, weights = w, offset = off,
    family = d$family, intercept = d$intercept))
  if (!isTRUE(m$converged) || m$rank != ncol(x) || m$df.residual <= 0 || any(!is.finite(m$coefficients)))
    stop(gettext("Training model failed to converge or is rank deficient."))
  phi <- if (fam %in% c("bernoulli", "binomial", "poisson")) 1 else
    sum(w * (y - m$fitted.values)^2 / d$family$variance(m$fitted.values)) / m$df.residual
  if (!is.finite(phi) || phi <= 0) stop(gettext("Invalid training dispersion."))
  if (is.null(z)) return(list(beta = m$coefficients, phi = phi))
  .glmJointFitMatrices(x, z[train, , drop = FALSE], y, w, off, d$family, fam, m$coefficients, phi)
}

.glmMatrixPrediction <- function(fitted, family, x, offset, z = NULL) {
  eta <- drop(x %*% fitted$beta) + offset
  mu <- family$linkinv(eta)
  if (any(!is.finite(c(eta, mu))) || !family$valideta(eta) || !family$validmu(mu) ||
      (family$link == "sqrt" && any(eta < 0))) stop(gettext("Predictions outside the model domain."))
  phi <- if (is.null(z)) rep(fitted$phi, length(mu)) else exp(drop(z %*% fitted$gamma))
  if (any(!is.finite(phi) | phi <= 0)) stop(gettext("Invalid predicted dispersion."))
  list(mu = mu, phi = phi)
}

.glmCrossValidation <- function(fit, dataset, options) {
  d <- .glmDiagnosticData(fit)
  if (any(fit$prior.weights <= 0) || !isTRUE(fit$converged) || d$rank != ncol(d$x)) stop(gettext("Validation requires a full-rank fitted design and positive weights."))
  fam <- if (options[["family"]] == "bernoulli") "bernoulli" else .glmNormFamily(fit)
  if (fam %in% c("bernoulli", "poisson") && any(d$w != 1)) stop(gettext("Validation requires unit-weight Bernoulli or Poisson data."))
  k <- as.integer(.glmOption(options, "glmCVFolds", 10)); reps <- as.integer(.glmOption(options, "glmCVRepeats", 1))
  if (k < 2L || reps < 1L || k * reps > 400L) stop(gettext("Invalid number of folds or repetitions."))
  n <- length(d$y); groupVar <- .glmOption(options, "glmCVGroup", "")
  data <- .glmAlignedData(fit, dataset)
  cvMode <- .glmOption(options, "glmCVModel", "classical")
  variable <- identical(cvMode, "variable")
  constantML <- identical(cvMode, "constantML") && fam %in% c("gaussian", "gamma", "inverseGaussian")
  if (variable && (!isTRUE(options[["glmVariableDispersion"]]) || !fam %in% c("gaussian", "gamma", "inverseGaussian")))
    stop(gettext("Enable the continuous variable dispersion model before validation."))
  z <- NULL
  if (variable) {
    vars <- .glmDispersionVars(fit, dataset, options)
    z <- .glmDispersionDesign(data, vars, fit$contrasts[intersect(names(fit$contrasts), vars)])
    if (nrow(z) != n || any(!is.finite(z))) stop(gettext("Incomplete dispersion design."))
  }
  if (constantML) z <- matrix(1, n, 1L, dimnames = list(NULL, "(Intercept)"))
  group <- if (nzchar(groupVar)) data[[groupVar]] else seq_len(n)
  if (length(group) != n || anyNA(group) || length(unique(group)) < k) stop(gettext("The number of independent groups must be at least the number of folds."))
  ci <- .glmOption(options, "glmCVCoverage", .95)
  seed <- .glmOption(options, "glmCVSeed", 42)
  had <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  if (had) previous <- get(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  on.exit(if (had) assign(".Random.seed", previous, envir = .GlobalEnv) else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) rm(".Random.seed", envir = .GlobalEnv), add = TRUE)
  set.seed(seed)
  group <- as.character(group); uniqueGroups <- unique(group)
  obs <- if (fam == "binomial") round(d$y * d$w) else d$y
  if (fam == "binomial" && any(abs(d$y*d$w - obs) > 1e-6)) stop(gettext("Binomial scores must correspond to integer success counts."))
  output <- vector("list", reps)
  for (r in seq_len(reps)) {
    foldMap <- setNames(sample(rep(seq_len(k), length.out = length(uniqueGroups))), uniqueGroups)
    fold <- unname(foldMap[group]); mu <- phi <- rep(NA_real_, n)
    for (f in seq_len(k)) {
      train <- fold != f; test <- !train
      if (sum(train) <= d$rank) stop(gettext("Too few training observations for the model."))
      result <- tryCatch({
        m <- .glmTrainingFit(d, train, d$y[train], fam, z)
        .glmMatrixPrediction(m, d$family, d$x[test, , drop = FALSE], d$offset[test], if (!is.null(z)) z[test, , drop = FALSE] else NULL)
      }, error = function(e) stop(gettextf("Repetition %1$s, fold %2$s: %3$s", r, f, conditionMessage(e))))
      mu[test] <- result$mu; phi[test] <- result$phi
    }
    w <- if (fam == "bernoulli") 1 else d$w
    lo <- .glmNormDistribution(fam, mu, phi, w, prob = (1 - ci)/2, what = "quantile")
    hi <- .glmNormDistribution(fam, mu, phi, w, prob = (1 + ci)/2, what = "quantile")
    logd <- .glmNormDistribution(fam, mu, phi, w, y = obs, what = "logdensity")
    if (anyNA(c(lo, hi, logd))) stop(gettext("A predictive distribution could not be evaluated."))
    discrete <- fam %in% c("bernoulli", "binomial", "poisson")
    pit <- .glmNormDistribution(fam, mu, phi, w, y = obs)
    if (discrete) pit <- pit - stats::runif(n) * exp(logd)
    nominal <- if (discrete) mean(.glmNormDistribution(fam, mu, phi, w, y = hi) - .glmNormDistribution(fam, mu, phi, w, y = lo - 1)) else ci
    auc <- NA_real_
    if (fam == "bernoulli" && length(unique(obs)) == 2L) {
      n1 <- sum(obs == 1); n0 <- n - n1
      auc <- (sum(rank(mu, ties.method = "average")[obs == 1]) - n1 * (n1 + 1)/2)/(n1*n0)
    }
    output[[r]] <- list(metrics = c(MAE = mean(abs(d$y - mu)), RMSE = sqrt(mean((d$y - mu)^2)),
      deviance = mean(d$family$dev.resids(d$y, mu, d$w)), NLL = -mean(logd),
      coverage = mean(obs >= lo & obs <= hi), expectedCoverage = nominal,
      Brier = if (fam == "bernoulli") mean((obs - mu)^2) else NA_real_, AUC = auc),
      predictions = data.frame(repetition = r, row = rownames(stats::model.frame(fit)), fold = fold,
        observed = obs, predicted = if (fam == "binomial") mu * w else mu, lower = lo, upper = hi, pit = pmax(0, pmin(1, pit)), dispersion = phi))
  }
  list(metrics = do.call(rbind, lapply(output, `[[`, "metrics")), predictions = do.call(rbind, lapply(output, `[[`, "predictions")), family = fam)
}

.glmCVPlot <- function(result) {
  ggplot2::ggplot(result$predictions, ggplot2::aes(x = pit)) +
    ggplot2::geom_histogram(breaks = seq(0, 1, by = .1), colour = "white", fill = "grey50") +
    ggplot2::geom_hline(yintercept = nrow(result$predictions) / 10, linetype = "dashed") +
    ggplot2::labs(x = gettext("Out-of-fold probability integral transform"), y = gettext("Count")) + jaspGraphs::themeJaspRaw()
}

.glmCVOutput <- function(jaspResults, fit, dataset, options) {
  if (!isTRUE(options[["glmCV"]]) || !is.null(jaspResults[["crossValidation"]])) return()
  box <- createJaspContainer(gettext("Predictive Validation")); box$position <- 15
  box$dependOn(optionsFromObject = jaspResults[["modelSummary"]], options = c("glmCV", "glmCVFolds", "glmCVRepeats", "glmCVSeed", "glmCVGroup", "glmCVCoverage", "glmCVPredictions", "glmCVModel", "glmVariableDispersion", "glmDispersionPredictors"))
  jaspResults[["crossValidation"]] <- box
  tab <- createJaspTable(gettext("Out-of-Fold Performance")); tab$position <- 1; box[["metrics"]] <- tab
  ans <- tryCatch(.glmCachedCV(jaspResults, fit, dataset, options, "full"), error = function(e) e)
  if (inherits(ans, "error")) { tab$setError(conditionMessage(ans)); return() }
  labels <- c(MAE = "MAE", RMSE = "RMSE", deviance = gettext("Mean predictive deviance"), NLL = gettext("Mean negative log likelihood"),
    coverage = gettext("Observed interval coverage"), expectedCoverage = gettext("Model-implied interval coverage"), Brier = gettext("Brier score"), AUC = "AUC")
  mat <- ans$metrics[, if (ans$family == "bernoulli") names(labels) else names(labels)[1:6], drop = FALSE]
  .glmAddData(tab, data.frame(metric = unname(labels[colnames(mat)]), mean = colMeans(mat), sd = apply(mat, 2L, stats::sd)),
    c(gettext("Metric"), gettext("Mean across repetitions"), gettext("SD across repetitions")))
  tab$addFootnote(switch(.glmOption(options, "glmCVModel", "classical"), variable = gettext("Joint mean and dispersion refitted in each training fold."), constantML = gettext("Continuous models refitted with ML constant dispersion; discrete models use the classical GLM."), gettext("Classical GLM refitted in each training fold.")))
  if (ans$family == "binomial") tab$addFootnote(gettext("MAE and RMSE use proportions; likelihood and interval coverage use counts."))
  tab$addFootnote(gettext("Predictive deviance is the family unit deviance with prior weights. Repetition SD is descriptive."))
  if (ans$family %in% c("bernoulli", "binomial", "poisson")) tab$addFootnote(gettext("Discretisation can increase interval coverage."))
  .glmCreatePlotPlaceholder(box, index = "calibration", title = gettext("Out-of-Fold Calibration"))
  .glmInsertPlot(box[["calibration"]], .glmCVPlot, result = ans)
  if (isTRUE(options[["glmCVPredictions"]])) {
    pred <- createJaspTable(gettext("Out-of-Fold Predictions")); pred$position <- 3; box[["predictions"]] <- pred
    .glmAddData(pred, ans$predictions, c(gettext("Repetition"), gettext("Case"), gettext("Fold"), gettext("Observed"), gettext("Predicted"), gettext("Lower"), gettext("Upper"), "PIT", gettext("Dispersion")))
  }
}

.glmNormCasesOutput <- function(jaspResults, fit, dataset, options, dispersion) {
  if (!isTRUE(options[["glmNormCases"]]) || !is.null(jaspResults[["normativeCases"]])) return()
  tab <- .glmNewTable(jaspResults, "normativeCases", gettext("Conditional Scores for Fitted Cases"), 16,
    c("glmNormCases", "glmVariableDispersion", "glmDispersionPredictors", "glmUseVariableDispersion", "glmNormStandard", "glmStandardMean", "glmStandardSD"))
  tryCatch({
    dm <- .glmNormModel(options, dispersion)
    data <- .glmAlignedData(fit, dataset)
    fam <- if (options[["family"]] == "bernoulli") "bernoulli" else .glmNormFamily(fit)
    w <- fit$prior.weights
    if (any(w <= 0) || (fam %in% c("poisson", "bernoulli") && any(w != 1))) stop(gettext("Conditional scores require positive weights and unit weights for Poisson or Bernoulli data."))
    off <- if (is.null(fit$offset)) rep(0, nrow(data)) else fit$offset
    pred <- .glmNormPredictions(fit, data, off, dm)
    y <- fit$y
    if (fam == "binomial") {
      count <- y * w
      if (any(abs(count - round(count)) > 1e-6)) stop(gettext("Binomial scores must correspond to integer success counts."))
      y <- round(count)
    }
    discrete <- fam %in% c("poisson", "binomial", "bernoulli")
    cdf <- .glmNormDistribution(fam, pred$mu, pred$phi, w, y = y)
    out <- data.frame(case = rownames(stats::model.frame(fit)), observed = y,
      predicted = if (fam == "binomial") pred$mu*w else pred$mu, percentile = 100*cdf)
    labels <- c(gettext("Case"), gettext("Observed"), gettext("Conditional mean"), gettext("Percentile"))
    if (discrete) {
      mid <- pmax(0, pmin(1, cdf - .5*exp(.glmNormDistribution(fam, pred$mu, pred$phi, w, y = y, what = "logdensity"))))
      out$mid <- 100*mid; labels <- c(labels, gettext("Mid-percentile")); cdf <- mid
    }
    out$z <- stats::qnorm(cdf)
    labels <- c(labels, gettext("Normal-equivalent z"))
    if (isTRUE(.glmOption(options, "glmNormStandard", TRUE))) {
      scale <- .glmScoreScale(options)
      out$standard <- .glmStandardScore(out$z, scale)
      labels <- c(labels, gettext("Standard score"))
      tab$addFootnote(gettextf("Standard score: target mean %1$s, SD %2$s.", scale[["mean"]], scale[["sd"]]))
    }
    .glmAddData(tab, out, labels)
    tab$addFootnote(if (is.null(dm)) gettext("Classical GLM; in-sample plug-in estimates.") else gettext("Variable dispersion model; in-sample plug-in estimates."))
    if (fam == "binomial") tab$addFootnote(gettext("Observed and expected success counts."))
    if (discrete) tab$addFootnote(gettext("Normal-equivalent z uses the mid-percentile."))
  }, error = function(e) tab$setError(conditionMessage(e)))
}


# Fixed-design parametric bootstrap for pointwise conditional quantile intervals.
# Simulate and refit once, then reuse compact coefficient draws across outputs.
.glmBootstrapFits <- function(fit, dataset, fam, dm = NULL, B = 199L, seed = 42L) {
  if (!isTRUE(fit$converged) || any(fit$prior.weights <= 0) || length(B) != 1L || !is.finite(B) || B < 99L || B > 1999L || B != as.integer(B)) stop(gettext("Invalid bootstrap settings or fitted model."))
  d <- .glmDiagnosticData(fit); n <- length(d$y)
  if (d$rank != ncol(d$x) || (fam %in% c("bernoulli", "poisson") && any(d$w != 1))) stop(gettext("Bootstrap requires a full-rank model and valid weights."))
  if (fam == "binomial" && (any(d$w != round(d$w)) || any(abs(d$y*d$w - round(d$y*d$w)) > 1e-6))) stop(gettext("Binomial counts must be integers."))
  data <- .glmAlignedData(fit, dataset)
  pred <- .glmNormPredictions(fit, data, d$offset, dm)
  z <- NULL
  if (!is.null(dm)) {
    z <- .glmDispersionDesign(data, dm$vars, dm$contrasts)[, names(dm$gamma), drop = FALSE]
  }
  had <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  if (had) previous <- get(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  on.exit(if (had) assign(".Random.seed", previous, envir = .GlobalEnv) else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) rm(".Random.seed", envir = .GlobalEnv), add = TRUE)
  set.seed(seed)
  mu <- pred$mu; phi <- pred$phi
  .glmDistributionValidate(fam, mu, phi, d$w)
  one <- function() {
    y <- switch(fam, gaussian = stats::rnorm(n, mu, sqrt(phi/d$w)),
      gamma = stats::rgamma(n, shape = d$w/phi, scale = mu*phi/d$w),
      inverseGaussian = statmod::rinvgauss(n, mean = mu, dispersion = phi/d$w),
      poisson = stats::rpois(n, mu), bernoulli = stats::rbinom(n, 1, mu),
      binomial = stats::rbinom(n, d$w, mu)/d$w)
    m <- .glmTrainingFit(d, rep(TRUE, n), y, fam, z)
    m[intersect(c("beta", "phi", "gamma"), names(m))]
  }
  sims <- lapply(seq_len(B), function(i) tryCatch(one(), error = function(e) NULL))
  sims <- Filter(Negate(is.null), sims)
  if (length(sims) < ceiling(.95*B)) stop(gettextf("Only %1$s/%2$s bootstrap fits succeeded; confidence intervals withheld.", length(sims), B))
  list(fits = sims, requested = B)
}

.glmPercentileBootstrap <- function(fit, dataset, grid, offset, w, probs, fam, dm = NULL,
                                    B = 199L, level = .95, seed = 42L, boot = NULL) {
  if (!is.finite(level) || level <= 0 || level >= 1 || !length(probs) || any(!is.finite(probs) | probs <= 0 | probs >= 1)) stop(gettext("Invalid confidence settings."))
  if (is.null(boot)) boot <- .glmBootstrapFits(fit, dataset, fam, dm, B, seed)
  if (as.double(length(boot$fits)) * nrow(grid) * length(probs) > 1e7) stop(gettext("Reduce the number of grid points, percentiles or bootstrap simulations."))
  xnew <- .glmNormDesign(fit, grid)
  znew <- if (is.null(dm)) NULL else .glmDispersionDesign(grid, dm$vars, dm$contrasts)[, names(dm$gamma), drop = FALSE]
  sims <- lapply(boot$fits, function(m) {
    p <- .glmMatrixPrediction(m, fit$family, xnew, offset, znew)
    v <- unlist(lapply(probs, function(pr) .glmNormDistribution(fam, p$mu, p$phi, w, prob = pr, what = "quantile")), use.names = FALSE)
    if (fam == "binomial") v <- v/w
    if (length(v) != nrow(grid)*length(probs) || any(!is.finite(v))) stop(gettext("Invalid bootstrap quantile for the selected grid."))
    v
  })
  mat <- do.call(cbind, sims)
  bounds <- apply(mat, 1L, stats::quantile, probs = c((1-level)/2, (1+level)/2), names = FALSE,
                  type = if (fam %in% c("bernoulli", "binomial", "poisson")) 1L else 7L)
  list(lower = bounds[1L, ], upper = bounds[2L, ], valid = length(sims), requested = boot$requested)
}

# Write fitted-case centiles back in the order of the original pre-deletion data.
.glmNormColumnValues <- function(fit, dataset, rawDataset, options, dispersion) {
  dm <- .glmNormModel(options, dispersion)
  data <- .glmAlignedData(fit, dataset)
  idx <- match(rownames(data), rownames(rawDataset))
  if (is.null(rawDataset) || anyNA(idx) || anyDuplicated(idx)) stop(gettext("Cannot align scores with the original rows."))
  vars <- unique(unlist(c(.glmModelVariables(fit), dm$vars, options[["dependent"]], options[["weights"]], options[["offset"]]), use.names = FALSE))
  vars <- vars[!is.na(vars) & nzchar(vars)]
  for (v in vars) if (!v %in% names(rawDataset) || !isTRUE(all.equal(as.character(data[[v]]), as.character(rawDataset[[v]][idx]))))
    stop(gettext("Original row alignment could not be verified."))
  fam <- if (options[["family"]] == "bernoulli") "bernoulli" else .glmNormFamily(fit)
  w <- fit$prior.weights
  off <- if (is.null(fit$offset)) rep(0, nrow(data)) else fit$offset
  p <- .glmNormPredictions(fit, data, off, dm)
  y <- fit$y
  if (fam == "binomial") {
    if (any(abs(y*w - round(y*w)) > 1e-6)) stop(gettext("Binomial scores must correspond to integer success counts."))
    y <- round(y*w)
  }
  cdf <- .glmNormDistribution(fam, p$mu, p$phi, w, y = y)
  discrete <- fam %in% c("bernoulli", "binomial", "poisson")
  mid <- if (discrete) pmax(0, pmin(1, cdf - .5*exp(.glmNormDistribution(fam, p$mu, p$phi, w, y = y, what = "logdensity")))) else cdf
  z <- stats::qnorm(mid); z[!is.finite(z)] <- NA_real_
  pad <- function(x) { v <- rep(NA_real_, nrow(rawDataset)); v[idx] <- x; v }
  list(percentile = pad(100*cdf), mid = if (discrete) pad(100*mid) else NULL, z = pad(z),
       standard = if (isTRUE(options[["glmSaveStandard"]])) pad(.glmStandardScore(z, .glmScoreScale(options))) else NULL)
}

.glmSaveNormColumns <- function(jaspResults, fit, dataset, rawDataset, options, dispersion) {
  if (!isTRUE(options[["glmSaveCentiles"]]) || !is.null(jaspResults[["normativeColumns"]])) return()
  box <- createJaspContainer(gettext("Saved Normative Scores")); box$position <- 17
  box$dependOn(optionsFromObject = jaspResults[["modelSummary"]], options = c("glmSaveCentiles", "glmCentilePrefix", "glmSaveMid", "glmSaveZ", "glmSaveStandard", "glmStandardMean", "glmStandardSD", "glmVariableDispersion", "glmDispersionPredictors", "glmUseVariableDispersion"))
  jaspResults[["normativeColumns"]] <- box
  tab <- createJaspTable(gettext("Saved Columns")); box[["summary"]] <- tab
  tryCatch({
    prefix <- trimws(.glmOption(options, "glmCentilePrefix", "GLM"))
    if (!nzchar(prefix)) stop(gettext("Enter a column prefix."))
    values <- .glmNormColumnValues(fit, dataset, rawDataset, options, dispersion)
    selected <- c("percentile", if (isTRUE(options[["glmSaveMid"]]) && !is.null(values$mid)) "mid", if (isTRUE(options[["glmSaveZ"]])) "z", if (isTRUE(options[["glmSaveStandard"]])) "standard")
    labels <- paste0(prefix, "_", selected)
    # Never overwrite columns belonging to the original data or another analysis.
    sourceVars <- unique(unlist(c(.glmModelVariables(fit), options[["dependent"]], options[["weights"]], options[["offset"]], options[["factors"]], options[["covariates"]], options[["glmDispersionPredictors"]]), use.names = FALSE))
    sourceVars <- jaspBase::decodeColNames(sourceVars[!is.na(sourceVars) & nzchar(sourceVars)])
    for (nm in labels) if (nm %in% sourceVars || (jaspBase:::columnExists(nm) && !jaspBase:::columnIsMine(nm)))
      stop(gettextf("Column %s already exists; choose a different prefix.", nm))
    for (i in seq_along(selected)) {
      key <- paste0("column", i)
      box[[key]] <- jaspBase::createJaspColumn(labels[i])
      box[[key]]$setScale(values[[selected[i]]])
    }
    .glmAddData(tab, data.frame(column = labels), gettext("Column"))
    if ("standard" %in% selected) {
      scale <- .glmScoreScale(options)
      tab$addFootnote(gettextf("Standard score: target mean %1$s, SD %2$s.", scale[["mean"]], scale[["sd"]]))
    }
    tab$addFootnote(gettext("In-sample scores. Excluded rows and infinite z scores are missing."))
  }, error = function(e) tab$setError(conditionMessage(e)))
}

# Custom plot snippets: interpret a small styling grammar, never eval user R code.
.glmCustomStyling <- function(p, code) {
  if (!is.character(code) || length(code) != 1L || is.na(code) || nchar(code) > 8000L)
    stop(gettext("Invalid custom styling expression."))
  expressions <- parse(text = code, keep.source = FALSE)
  allowed <- c("theme", "theme_classic", "theme_bw", "theme_minimal", "theme_light", "theme_dark", "theme_grey",
    "theme_linedraw", "theme_void", "element_text", "element_line", "element_rect", "element_blank", "margin",
    "labs", "ggtitle", "xlab", "ylab", "scale_colour_manual", "scale_color_manual", "scale_fill_manual",
    "scale_linetype_manual", "scale_shape_manual", "scale_colour_brewer", "scale_fill_brewer",
    "scale_colour_viridis_d", "scale_fill_viridis_d", "scale_x_continuous", "scale_y_continuous",
    "scale_x_discrete", "scale_y_discrete", "guide_legend", "guides")
  # Only literals and the listed constructors can be passed as arguments.
  # Function references, namespaces other than ggplot2, data access, assignments,
  # and general evaluation are deliberately unsupported.
  nameOf <- function(head) {
    if (is.symbol(head)) return(as.character(head))
    if (is.call(head) && length(head) == 3L && identical(head[[1L]], as.name("::")) &&
        identical(head[[2L]], as.name("ggplot2")) && is.symbol(head[[3L]])) return(as.character(head[[3L]]))
    stop(gettext("Unsupported styling function."))
  }
  nodes <- 0L
  interpret <- function(expr, depth = 0L) {
    nodes <<- nodes + 1L
    if (nodes > 500L || depth > 25L) stop(gettext("Styling expression is too complex."))
    if (is.null(expr) || is.atomic(expr)) return(expr)
    if (is.symbol(expr)) {
      if (identical(expr, as.name("NA"))) return(NA)
      stop(gettext("Use literal values in styling expressions."))
    }
    if (!is.call(expr)) stop(gettext("Unsupported styling expression."))
    name <- nameOf(expr[[1L]])
    if (!name %in% c(allowed, "c", "list", "unit", "-")) stop(gettextf("Unsupported styling function: %s.", name))
    raw <- as.list(expr)[-1L]
    if (startsWith(name, "scale_")) {
      allowedArgs <- c("name", "values", "limits", "breaks", "labels", "drop", "na.translate", "na.value", "palette", "direction", "option", "begin", "end", "alpha", "position", "aesthetics")
      if (length(raw) && (is.null(names(raw)) || any(!names(raw) %in% allowedArgs)))
        stop(gettext("Use named, supported scale arguments (e.g. values, name, breaks or labels)."))
    }
    args <- lapply(raw, interpret, depth = depth + 1L)
    if (name == "-") {
      if (length(args) != 1L || !is.numeric(args[[1L]]) || length(args[[1L]]) != 1L) stop(gettext("Only literal negative numbers are accepted."))
      return(-args[[1L]])
    }
    if (name %in% c("c", "list")) return(do.call(get(name, envir = baseenv()), args))
    if (name == "unit") return(do.call(grid::unit, args))
    do.call(getExportedValue("ggplot2", name), args)
  }
  # Split additive expressions so p + theme(...) + labs(...) works, without
  # handing the plot or any other live object to user-selected constructors.
  flatten <- function(expr, depth = 0L) {
    if (depth > 25L) stop(gettext("Styling expression is too complex."))
    if (is.call(expr) && identical(expr[[1L]], as.name("+")) && length(expr) == 3L)
      return(c(flatten(expr[[2L]], depth+1L), flatten(expr[[3L]], depth+1L)))
    if (identical(expr, as.name("p"))) return(list())
    list(expr)
  }
  for (expr in expressions) for (component in flatten(expr)) {
    if (!is.call(component) || !nameOf(component[[1L]]) %in% setdiff(allowed, c("element_text", "element_line", "element_rect", "element_blank", "margin", "guide_legend")))
      stop(gettext("Enter ggplot2 styling layers, such as theme(...) or labs(...)."))
    p <- p + interpret(component)
  }
  p
}

.glmStylePlot <- function(p, options, continuous, xlim, ylim, colourLevels) {
  choice <- .glmOption(options, "glmPalette", "default")
  if (colourLevels > 0L && choice != "default") {
    if (choice %in% c("custom", "okabe")) {
      colours <- if (choice == "okabe") c("#0072B2", "#E69F00", "#009E73", "#D55E00", "#56B4E9", "#CC79A7", "#F0E442", "#000000") else
        vapply(.glmParseList(.glmOption(options, "glmManualPalette", "")), .glmThemeColour, character(1), label = gettext("palette"))
      if (length(colours) < colourLevels) stop(gettext("The palette contains fewer colours than the plotted groups."))
      p <- p + ggplot2::scale_colour_manual(values = colours) + ggplot2::scale_fill_manual(values = colours)
    } else if (choice %in% c("viridis", "cividis")) {
      p <- p + ggplot2::scale_colour_viridis_d(option = choice) + ggplot2::scale_fill_viridis_d(option = choice)
    } else if (choice %in% c("dark2", "set2")) {
      if (colourLevels > 8L) stop(gettext("This palette supports at most eight groups."))
      pal <- if (choice == "dark2") "Dark2" else "Set2"
      p <- p + ggplot2::scale_colour_brewer(palette = pal) + ggplot2::scale_fill_brewer(palette = pal)
    } else stop(gettext("Unknown colour palette."))
  }
  labels <- c(title = "glmTitle", x = "glmXLabel", y = "glmYLabel", colour = "glmColourLabel", linetype = "glmLineLabel", shape = "glmLineLabel")
  args <- lapply(labels, function(key) .glmOption(options, key, "")); args <- args[vapply(args, nzchar, logical(1))]
  if (length(args)) p <- p + do.call(ggplot2::labs, args)
  if (isTRUE(options[["glmLogX"]])) {
    if (!continuous || (!is.null(xlim) && any(xlim <= 0))) stop(gettext("Logarithmic horizontal scales require positive continuous values."))
    x <- p$data[[if ("xplot" %in% names(p$data)) "xplot" else "x"]]
    if (any(x <= 0, na.rm = TRUE)) stop(gettext("The horizontal axis contains non-positive values."))
    for (layer in p$layers) if (is.data.frame(layer$data)) {
      key <- if ("xplot" %in% names(layer$data)) "xplot" else "x"
      if (key %in% names(layer$data) && any(layer$data[[key]] <= 0, na.rm = TRUE))
        stop(gettext("A plotted observation has a non-positive horizontal value."))
    }
    p <- p + ggplot2::scale_x_log10()
  }
  if (isTRUE(options[["glmLogY"]])) {
    if ((!is.null(ylim) && any(ylim <= 0)) || any(p$data$y <= 0, na.rm = TRUE)) stop(gettext("Logarithmic vertical scales require positive values."))
    # Reject nonpositive plotted observations and intervals rather than silently dropping them.
    for (layer in p$layers) {
      data <- if (is.data.frame(layer$data)) layer$data else p$data
      fields <- "y"
      if (inherits(layer$geom, c("GeomRibbon", "GeomErrorbar"))) fields <- c(fields, "lo", "hi", "lower", "upper")
      if (any(vapply(intersect(fields, names(data)), function(v) any(data[[v]] <= 0, na.rm = TRUE), logical(1))))
        stop(gettext("A plotted observation or interval is non-positive."))
    }
    p <- p + ggplot2::scale_y_log10()
  }
  p <- p + (if (isTRUE(options[["glmFlip"]])) ggplot2::coord_flip(xlim = xlim, ylim = ylim) else ggplot2::coord_cartesian(xlim = xlim, ylim = ylim)) +
    .glmPlotTheme(options) + ggplot2::theme(legend.position = .glmOption(options, "glmPlotLegend", "right"))
  if (isTRUE(options[["glmCustomPlot"]])) p <- .glmCustomStyling(p, .glmOption(options, "glmCustomPlotCode", ""))
  p
}

.glmIndividualCIOptions <- function() c("glmIndividualCIMethod", "glmIndividualCI", "glmIndividualCILevel", "glmIndividualCISimulations", "glmIndividualCISeed")

# Cache in the analysis result, not in the R global environment. The model
# dependencies invalidate the cache; exact keys guard changes in simulation options.
.glmCachedBootstrap <- function(jaspResults, fit, dataset, fam, dm, B, seed) {
  key <- list(family = fam, variable = !is.null(dm), vars = dm$vars, beta = if (is.null(dm)) stats::coef(fit) else dm$beta, gamma = dm$gamma, B = B, seed = seed)
  state <- jaspResults[["glmBootstrapCache"]]
  if (is.null(state)) {
    state <- createJaspState()
    state$dependOn(optionsFromObject = jaspResults[["modelSummary"]], options = c("glmVariableDispersion", "glmDispersionPredictors"))
    jaspResults[["glmBootstrapCache"]] <- state
    entries <- list()
  } else entries <- state$object
  for (entry in entries) if (identical(entry$key, key)) return(entry$value)
  value <- .glmBootstrapFits(fit, dataset, fam, dm, B, seed)
  # Retain up to three settings, including separate classical and joint models.
  state$object <- tail(c(entries, list(list(key = key, value = value))), 3L)
  value
}

.glmIndividualBounds <- function(fit, profile, offset, w, y, fam, dm, boot, level) {
  if (!is.finite(level) || level <= 0 || level >= 1) stop(gettext("Invalid confidence level."))
  x <- .glmNormDesign(fit, profile)
  z <- if (is.null(dm)) NULL else .glmDispersionDesign(profile, dm$vars, dm$contrasts)[, names(dm$gamma), drop = FALSE]
  a <- vapply(boot$fits, function(m) {
    p <- .glmMatrixPrediction(m, fit$family, x, offset, z)
    scores <- .glmNormSummary(fam, y, p$mu, p$phi, w)
    unname(scores)
  }, numeric(5L))
  rownames(a) <- c("mean", "sd", "percentile", "mid", "z")
  bounds <- matrix(NA_real_, 2L, 7L, dimnames = list(NULL, c(rownames(a), "T", "standard")))
  # Quantile interpolation is performed on the percentile scale, then
  # transformed monotonically; avoid interpolation involving +/-Inf z values.
  alpha <- (1-level)/2
  for (v in c("mean", "sd", "percentile", if (fam %in% c("bernoulli", "binomial", "poisson")) "mid")) {
    if (any(!is.finite(a[v, ]))) stop(gettext("A bootstrap profile prediction is invalid."))
    bounds[, v] <- stats::quantile(a[v, ], c(alpha, 1-alpha), names = FALSE, type = 7L)
  }
  bounds[, "z"] <- stats::qnorm(bounds[, if (fam %in% c("bernoulli", "binomial", "poisson")) "mid" else "percentile"]/100)
  bounds[, "T"] <- 50+10*bounds[, "z"]; bounds[, "standard"] <- 100+15*bounds[, "z"]
  bounds
}

# Append formulas using the exact same refitted parameter draws as individual
# intervals. Each spreadsheet block references the original numeric inputs;
# only derived cells are relocated. Summary ranges contain all valid refits.
.glmAppendCIExport <- function(rows, boot, designNames, link, fam, precisionWeighted, hasOffset, format, dispersionNames, level) {
  if (!is.finite(level) || level <= 0 || level >= 1) stop(gettext("Invalid confidence level."))
  isR <- identical(format, "r"); discrete <- fam %in% c("bernoulli", "binomial", "poisson")
  n <- length(boot$fits); alpha <- (1-level)/2
  extra <- list(); nextCell <- nrow(rows)
  add <- function(label, location, formula) {
    extra[[length(extra)+1L]] <<- data.frame(component = label, location = location, formula = formula, stringsAsFactors = FALSE)
  }
  num <- function(x) .glmExportNumber(x, if (format %in% c("calcComma", "excelFr")) "," else ".", if (isR) 17L else 15L)
  sep <- if (format == "excel") "," else ";"
  if (!isR) {
    firstOutput <- which(startsWith(rows$formula, "="))[1L]
    if (is.na(firstOutput) || n * (nrow(rows)-firstOutput+1L + 1L + as.integer(discrete)) + nrow(rows)+16L > 16384L)
      stop(gettext("The export exceeds the spreadsheet column limit; reduce bootstrap simulations or use R."))
  }
  locations <- midLocations <- character(n)
  for (i in seq_len(n)) {
    m <- boot$fits[[i]]
    block <- .glmExportFormulas(m$beta, designNames, link, fam, phi = if (is.null(m$gamma)) m$phi else 1,
      precisionWeighted = precisionWeighted, hasOffset = hasOffset, format = format, gamma = m$gamma, dispersionNames = dispersionNames)
    if (isR) {
      code <- block$formula[grepl(" <- ", block$formula, fixed = TRUE) & !grepl(" <- NA_real_$", block$formula)]
      locations[i] <- paste0("boot_", i)
      result <- if (discrete) "c(percentile, mid_percentile)" else "percentile"
      add(gettextf("Bootstrap draw %s", i), locations[i], paste0(locations[i], " <- local({", paste(code, collapse = "; "), "; ", result, "})"))
    } else {
      derived <- which(startsWith(block$formula, "="))
      new <- vapply(nextCell + seq_along(derived), .glmExportCell, character(1))
      mapping <- setNames(new, block$location[derived]); nextCell <- nextCell+length(derived)
      # Match complete cell tokens only (not the E2 in a scientific number).
      remap <- function(s) {
        matches <- gregexpr("(?<![A-Za-z0-9_.])[A-Z]+2(?![A-Za-z0-9_.])", s, perl = TRUE)
        tokens <- regmatches(s, matches)[[1L]]
        if (length(tokens)) { hit <- tokens %in% names(mapping); tokens[hit] <- unname(mapping[tokens[hit]]); regmatches(s, matches) <- list(tokens) }
        s
      }
      for (j in seq_along(derived)) add(gettextf("Bootstrap %1$s: %2$s", i, block$component[derived[j]]), new[j], remap(block$formula[derived[j]]))
      locations[i] <- new[match(which(block$component == gettext("Conditional percentile")), derived)]
      if (discrete) midLocations[i] <- new[match(which(block$component == gettext("Conditional mid-percentile")), derived)]
    }
  }
  if (isR) {
    add(gettext("Bootstrap scores"), "bootstrap_scores", paste0("bootstrap_scores <- cbind(", paste(locations, collapse = ", "), ")"))
    for (j in seq_len(if (discrete) 2L else 1L)) {
      variable <- if (j == 1L) "percentile_ci" else "mid_percentile_ci"
      add(if (j == 1L) gettext("Percentile CI") else gettext("Mid-percentile CI"), variable, paste0(variable, " <- quantile(bootstrap_scores[", j, ", ], probs = c(", num(alpha), ", ", num(1-alpha), "), type = 7, names = FALSE)"))
    }
  } else {
    for (loc in if (discrete) list(locations, midLocations) else list(locations)) {
      refs <- vapply(nextCell+seq_along(loc), .glmExportCell, character(1)); nextCell <- nextCell+length(loc)
      for (j in seq_along(loc)) add(gettextf("Bootstrap score %s", j), refs[j], paste0("=", loc[j]))
      fun <- if (format == "excelFr") "CENTILE.INCLURE" else "PERCENTILE.INC"
      range <- paste0(refs[1L], ":", tail(refs, 1L)); count <- if (format == "excelFr") "NB" else "COUNT"; iff <- if (format == "excelFr") "SI" else "IF"
      for (pr in c(alpha, 1-alpha)) {
        nextCell <- nextCell+1L
        # COUNT prevents blank cells from silently reducing the number of draws.
        expr <- paste0("=", iff, "(", count, "(", range, ")=", n, sep, fun, "(", range, sep, num(pr), ")", sep, "NA())")
        add(paste0(if (identical(loc, locations)) gettext("Percentile CI") else gettext("Mid-percentile CI"), if (pr == alpha) gettext(" lower") else gettext(" upper")), .glmExportCell(nextCell), expr)
      }
    }
  }
  do.call(rbind, c(list(rows), extra))
}

.glmCachedCV <- function(jaspResults, fit, dataset, options, modelKey) {
  key <- list(model = modelKey, mode = .glmOption(options, "glmCVModel", "classical"),
    beta = stats::coef(fit), settings = lapply(c("glmCVFolds", "glmCVRepeats", "glmCVSeed", "glmCVGroup", "glmCVCoverage", "glmDispersionPredictors"), function(k) options[[k]]))
  state <- jaspResults[["glmPredictiveCache"]]
  if (is.null(state)) {
    state <- createJaspState()
    state$dependOn(optionsFromObject = jaspResults[["modelSummary"]], options = c("glmCVFolds", "glmCVRepeats", "glmCVSeed", "glmCVGroup", "glmCVCoverage", "glmVariableDispersion", "glmDispersionPredictors"))
    jaspResults[["glmPredictiveCache"]] <- state; entries <- list()
  } else entries <- state$object
  for (entry in entries) if (identical(entry$key, key)) return(entry$value)
  value <- .glmCrossValidation(fit, dataset, options)
  state$object <- tail(c(entries, list(list(key = key, value = value))), 3L)
  value
}

.glmComparisonOutput <- function(jaspResults, fit, dataset, options, dispersion) {
  if (!isTRUE(options[["glmCompareModels"]]) || !is.null(jaspResults[["glmComparison"]])) return()
  tab <- .glmNewTable(jaspResults, "glmComparison", gettext("Model Comparison (Maximum Likelihood)"), 18,
    c("glmCompareModels", "glmCompareCV", "glmCVFolds", "glmCVRepeats", "glmCVSeed", "glmCVGroup", "glmCVCoverage", "glmVariableDispersion", "glmDispersionPredictors"))
  tryCatch({
    null <- jaspResults[["glmModels"]][["object"]][["nullModel"]]
    if (!identical(rownames(stats::model.frame(null)), rownames(stats::model.frame(fit))) || !identical(null$prior.weights, fit$prior.weights) ||
        !identical(null$y, fit$y) || !identical(null$offset, fit$offset)) stop(gettext("Model comparison requires identical observations, weights and offsets."))
    fam <- .glmNormFamily(fit)
    continuous <- fam %in% c("gaussian", "gamma", "inverseGaussian")
    if (any(fit$prior.weights <= 0) || (options[["family"]] %in% c("poisson", "bernoulli") && any(fit$prior.weights != 1)))
      stop(gettext("Likelihood comparison requires positive weights and unit weights for Poisson or Bernoulli data."))
    getML <- function(m) {
      if (!isTRUE(m$converged) || any(!is.finite(stats::coef(m)))) stop(gettext("Model comparison requires converged full-rank models."))
      if (continuous) {
        a <- .glmDispersionML(m, dataset, character())
        c(ll = a$logLik, k = length(a$beta)+length(a$gamma))
      } else {
        l <- stats::logLik(m); c(ll = as.numeric(l), k = attr(l, "df"))
      }
    }
    useVariable <- isTRUE(options[["glmVariableDispersion"]])
    if (useVariable && (is.null(dispersion) || !is.null(dispersion$error))) stop(gettext("Variable dispersion model is unavailable."))
    h1 <- if (useVariable) c(ll = dispersion$null$logLik, k = length(dispersion$null$beta)+length(dispersion$null$gamma)) else getML(fit)
    vals <- rbind(getML(null), h1)
    names <- c("H0", "H1")
    if (useVariable) { vals <- rbind(vals, c(ll = dispersion$logLik, k = length(dispersion$beta)+length(dispersion$gamma))); names <- c(names, gettext("H1: variable dispersion")) }
    lr <- c(NA_real_, 2*diff(vals[, "ll"])); df <- c(NA_real_, diff(vals[, "k"]))
    # Withhold likelihood tests for no extra df or failed nesting/optimisation.
    x0 <- stats::model.matrix(null); x1 <- stats::model.matrix(fit)
    if (qr(cbind(x1, x0))$rank != qr(x1)$rank) lr[2L] <- NA_real_
    lr[!is.na(lr) & lr < -1e-5] <- NA_real_; lr <- pmax(lr, 0)
    p <- rep(NA_real_, length(df)); ok <- which(!is.na(lr) & !is.na(df) & df > 0)
    p[ok] <- stats::pchisq(lr[ok], df[ok], lower.tail = FALSE)
    if (.glmOption(options,"glmCovariance","model")=="multiCluster") { p[] <- NA_real_; tab$addFootnote(gettext("Independence-based likelihood-ratio p-values are withheld for cluster-robust inference.")) }
    aic <- -2*vals[, "ll"]+2*vals[, "k"]
    out <- data.frame(model = names, k = vals[, "k"], ll = vals[, "ll"], AIC = aic,
      BIC = -2*vals[, "ll"]+log(nrow(x1))*vals[, "k"], deltaAIC = aic-min(aic), LR = lr, df = df, p = p)
    labels <- c(gettext("Model"), gettext("Parameters"), gettext("Log likelihood"), "AIC", "BIC", "Delta AIC", "LR", "df", "p")
    if (isTRUE(options[["glmCompareCV"]])) {
      classical <- options; classical[["glmCVModel"]] <- if (continuous) "constantML" else "classical"
      cvNLL <- c(mean(.glmCachedCV(jaspResults, null, dataset, classical, "null")$metrics[, "NLL"]),
        mean(.glmCachedCV(jaspResults, fit, dataset, classical, "full")$metrics[, "NLL"]))
      if (useVariable) {
        variable <- options; variable[["glmCVModel"]] <- "variable"
        cvNLL <- c(cvNLL, mean(.glmCachedCV(jaspResults, fit, dataset, variable, "full")$metrics[, "NLL"]))
      }
      out$cvNLL <- cvNLL
      labels <- c(labels, gettext("CV mean negative log likelihood"))
      tab$addFootnote(gettext("Identical fold settings; training-only maximum likelihood fits."))
    }
    .glmAddData(tab, out, labels, "p")
    tab$addFootnote(gettext("Likelihood tests compare consecutive nested models. Continuous-family likelihoods use ML dispersion, not Pearson dispersion. BIC uses the number of fitted rows."))
  }, error = function(e) tab$setError(conditionMessage(e)))
}

# Export standard-score transformations and, when available, the corresponding
# monotone transformations of percentile CI endpoints. Spreadsheet tails yield
# an error at 0/100, while R retains mathematically infinite z values.
# NULL retains the historical direct-helper output for existing scripts. The
# JASP analysis always passes a named scale or FALSE (only normal-equivalent z).
.glmAppendScoreExport <- function(rows, fam, format, scale = NULL) {
  discrete <- fam %in% c("bernoulli", "binomial", "poisson")
  isR <- identical(format, "r")
  sourceLabel <- if (discrete) gettext("Conditional mid-percentile") else gettext("Conditional percentile")
  source <- rows$location[which(rows$component==sourceLabel & (startsWith(rows$formula,"=") | grepl(" <- ",rows$formula,fixed=TRUE) & !grepl(" <- NA_real_$",rows$formula)))[1L]]
  # The first matching row always belongs to the fitted model, not a draw.
  if (length(source) != 1L || is.na(source)) stop(gettext("Could not locate the exported percentile."))
  add <- function(label, variable, expression) {
    location <- if (isR) variable else .glmExportCell(nrow(rows)+1L)
    if (!isR && nrow(rows) >= 16384L) stop(gettext("The export exceeds the spreadsheet column limit."))
    rows <<- rbind(rows, data.frame(component = label, location = location,
      formula = if (isR) paste0(variable, " <- ", expression) else paste0("=", expression), stringsAsFactors = FALSE))
    location
  }
  legacy <- is.null(scale)
  if (legacy) scale <- c(mean = 100, sd = 15)
  showStandard <- !identical(scale, FALSE)
  num <- function(x) .glmExportNumber(x, if (format %in% c("excelFr", "calcComma")) "," else ".", if (isR) 17L else 15L)
  scoreExpr <- function(z) paste0("(", num(scale[["mean"]]), ")+(" , num(scale[["sd"]]), ")*", z)
  if (isR) {
    z <- add(gettext("Normal-equivalent z"), "z", paste0("stats::qnorm(", source, "/100)"))
    if (legacy) add(gettext("T score"), "T_score", paste0("50+10*", z))
    if (showStandard) add(gettext("Standard score"), "standard_score", scoreExpr(z))
    ci <- if (discrete) "mid_percentile_ci" else "percentile_ci"
    if (ci %in% rows$location) {
      zci <- add(gettext("Normal-equivalent z CI"), "z_ci", paste0("stats::qnorm(", ci, "/100)"))
      if (legacy) add(gettext("T score CI"), "T_score_ci", paste0("50+10*", zci))
      if (showStandard) add(gettext("Standard score CI"), "standard_score_ci", scoreExpr(zci))
    }
  } else {
    norm <- if (format == "excelFr") "LOI.NORMALE.STANDARD.INVERSE.N" else "NORM.S.INV"
    z <- add(gettext("Normal-equivalent z"), "z", paste0(norm, "(", source, "/100)"))
    if (legacy) add(gettext("T score"), "T_score", paste0("50+10*", z))
    if (showStandard) add(gettext("Standard score"), "standard_score", scoreExpr(z))
    ci <- if (discrete) gettext("Mid-percentile CI") else gettext("Percentile CI")
    for (side in c(gettext(" lower"), gettext(" upper"))) {
      i <- match(paste0(ci, side), rows$component)
      if (!is.na(i)) {
        zci <- add(paste0(gettext("Normal-equivalent z CI"), side), "z_ci", paste0(norm, "(", rows$location[i], "/100)"))
        if (legacy) add(paste0(gettext("T score CI"), side), "T_score_ci", paste0("50+10*", zci))
        if (showStandard) add(paste0(gettext("Standard score CI"), side), "standard_score_ci", scoreExpr(zci))
      }
    }
  }
  rows
}

# Model-based first-order covariance for the actual normative estimator.
# For Pearson dispersion, use the exponential-dispersion-model moments
# and account for estimating beta. The Gaussian identity case uses the
# exact variance of the residual variance estimator on the delta scale.
.glmParametricSpec <- function(fit, fam, dm = NULL) {
  d <- .glmDiagnosticData(fit)
  beta <- stats::coef(fit); p <- length(beta)
  if (!isTRUE(fit$converged) || d$rank != p || any(!is.finite(beta)) || any(fit$prior.weights <= 0) || d$df <= 0)
    stop(gettext("Delta intervals require a converged, full-rank model and positive weights."))
  discrete <- fam %in% c("poisson", "binomial", "bernoulli")
  if (fam %in% c("poisson", "bernoulli") && any(d$w != 1)) stop(gettext("Unit weights are required."))
  if (!is.null(dm)) {
    theta <- c(dm$beta, dm$gamma); V <- dm$vcov
  } else {
    V <- stats::vcov(fit); theta <- beta
    if (!discrete) {
      phi <- summary(fit)$dispersion
      if (!is.finite(phi) || phi <= 0) stop(gettext("Positive dispersion is required."))
      n <- length(d$mu)
      # Var(T_i)/phi^2, T_i = w_i (Y_i-mu_i)^2/V(mu_i).
      kurt <- switch(fam, gaussian = rep(0, n), gamma = 6*phi/d$w,
                     inverseGaussian = 15*phi*d$mu/d$w)
      vp <- switch(fam, gaussian = rep(0, n), gamma = 2/d$mu, inverseGaussian = 3/d$mu)
      eta <- drop(d$x %*% beta) + d$offset
      a <- drop(crossprod(d$x, vp * fit$family$mu.eta(eta)))
      # The first-order covariance with beta cancels; subtract the projection
      # of the Pearson estimating equation onto the mean score.
      vl <- (sum(2+kurt) - drop(crossprod(a, V %*% a))) / n^2
      if (fam == "gaussian" && fit$family$link == "identity") vl <- 2/d$df
      if (!is.finite(vl) || vl <= 0) stop(gettext("Invalid model-based dispersion covariance."))
      V <- rbind(cbind(V, 0), c(rep(0, p), vl))
      theta <- c(beta, log(phi))
    }
  }
  V <- unname(as.matrix(V)); V <- (V+t(V))/2
  if (any(!is.finite(c(theta,V))) || !identical(dim(V), rep(length(theta),2L)) ||
      any(diag(V) <= 0) || min(eigen(V, symmetric=TRUE, only.values=TRUE)$values) < -1e-8*max(diag(V)))
    stop(gettext("Invalid parameter covariance."))
  list(theta=unname(theta), V=V, p=p, variable=!is.null(dm), discrete=discrete,
       step=1e-4*pmax(abs(theta), sqrt(diag(V)), 1e-6))
}

.glmDeltaParameters <- function(spec, theta=spec$theta) {
  out <- list(beta=theta[seq_len(spec$p)])
  if (spec$variable) out$gamma <- theta[-seq_len(spec$p)]
  else out$phi <- if (spec$discrete) 1 else exp(theta[spec$p+1L])
  out
}

.glmDeltaEvaluate <- function(spec, fun, level) {
  if (!is.finite(level) || level <= 0 || level >= 1) stop(gettext("Invalid confidence level."))
  value <- fun(.glmDeltaParameters(spec))
  G <- vapply(seq_along(spec$theta), function(j) {
    a <- b <- spec$theta; a[j] <- a[j]+spec$step[j]; b[j] <- b[j]-spec$step[j]
    (fun(.glmDeltaParameters(spec,a))-fun(.glmDeltaParameters(spec,b)))/(2*spec$step[j])
  }, numeric(length(value)))
  G <- matrix(G, nrow=length(value)); v <- rowSums((G %*% spec$V)*G)
  se <- sqrt(ifelse(is.finite(v) & v >= -1e-10, pmax(0,v), NA_real_))
  z <- stats::qnorm((1+level)/2)
  out <- rbind(value-z*se,value+z*se)
  out[,!is.finite(value)] <- NA_real_
  out
}

# The CDF depends on at most two scalar predictors. Project the full
# parameter covariance before differentiating, retaining their covariance.
.glmDeltaIndividual <- function(fit, profile, offset, w, y, fam, dm, level) {
  spec <- .glmParametricSpec(fit,fam,dm)
  x <- .glmNormDesign(fit,profile)
  z <- if (is.null(dm)) matrix(1,1L,1L) else .glmDispersionDesign(profile,dm$vars,dm$contrasts)[,names(dm$gamma),drop=FALSE]
  A <- if (spec$discrete) x else rbind(cbind(x,matrix(0,1L,ncol(z))),cbind(matrix(0,1L,ncol(x)),z))
  projected <- list(theta=drop(A%*%spec$theta), V=A%*%spec$V%*%t(A), p=1L,
                    variable=FALSE, discrete=spec$discrete, step=rep(1e-5,nrow(A)))
  projected$theta[1L] <- projected$theta[1L]+offset
  fun <- function(m) {
    p <- .glmMatrixPrediction(m,fit$family,matrix(1,1L,1L),0)
    s <- .glmNormSummary(fam,y,p$mu,p$phi,w)
    c(mean=s[["mean"]],sd=log(s[["sd"]]),percentile=stats::qnorm(s[["percentile"]]/100),
      mid=if(spec$discrete) stats::qnorm(s[["mid"]]/100) else NA_real_)
  }
  b <- .glmDeltaEvaluate(projected,fun,level); colnames(b) <- c("mean","sd","percentile","mid")
  if (fam=="gaussian" && fit$family$link=="identity") {
    zscore <- fun(.glmDeltaParameters(projected))[["percentile"]]
    if (is.finite(zscore)) {
      g <- c(-sqrt(w/exp(projected$theta[2L])),-zscore/2)
      se <- sqrt(max(0,drop(crossprod(g,projected$V%*%g))))
      b[,"percentile"] <- zscore+c(-1,1)*stats::qnorm((1+level)/2)*se
    }
  }
  b[,"sd"] <- exp(b[,"sd"])
  if (fam != "gaussian") b[,"mean"] <- pmax(0,b[,"mean"])
  if (fam %in% c("bernoulli","binomial")) b[,"mean"] <- pmin(w,b[,"mean"])
  zci <- b[,if(spec$discrete) "mid" else "percentile"]
  b[,c("percentile","mid")] <- 100*stats::pnorm(b[,c("percentile","mid")])
  cbind(b,z=zci,T=50+10*zci,standard=100+15*zci)
}

.glmDeltaQuantiles <- function(fit, grid, offset, w, probs, fam, dm, level) {
  spec <- .glmParametricSpec(fit,fam,dm)
  if (spec$discrete) stop(gettext("Use bootstrap intervals for discrete quantile curves."))
  x <- .glmNormDesign(fit,grid)
  z <- if(is.null(dm)) NULL else .glmDispersionDesign(grid,dm$vars,dm$contrasts)[,names(dm$gamma),drop=FALSE]
  if (as.double(nrow(x))*length(probs)*length(spec$theta)>1e7) stop(gettext("Reduce the prediction grid or number of percentiles."))
  fun <- function(m) {
    p <- .glmMatrixPrediction(m,fit$family,x,offset,z)
    v <- unlist(lapply(probs,function(pr) .glmNormDistribution(fam,p$mu,p$phi,w,prob=pr,what="quantile")),use.names=FALSE)
    if(fam=="gaussian") v else log(v)
  }
  b <- .glmDeltaEvaluate(spec,fun,level)
  if(fam!="gaussian") b <- exp(b)
  list(lower=b[1L,],upper=b[2L,])
}

# Compact delta export: project V onto eta and log(phi), then differentiate
# the conditional CDF in those scalar arguments only. No perturbed coefficient
# blocks or full covariance tables are needed. The profile remains editable.
.glmAppendDeltaExport <- function(rows,spec,designNames,link,fam,precisionWeighted,hasOffset,format,dispersionNames,level) {
  if (!is.finite(level) || level<=0 || level>=1) stop(gettext("Invalid confidence level."))
  isR <- format=="r"; fr <- format=="excelFr"; sep <- if(isR || format=="excel") "," else ";"
  num <- function(x) .glmExportNumber(x,if(format %in% c("calcComma","excelFr")) "," else ".",if(isR) 17L else 15L)
  call <- function(name,...) paste0(name,"(",paste(c(...),collapse=sep),")")
  normInv <- function(x) call(if(isR) "stats::qnorm" else if(fr) "LOI.NORMALE.STANDARD.INVERSE.N" else "NORM.S.INV",paste0("(",x,")/100"))
  normCDF <- function(x) if(isR) paste0("100*stats::pnorm(",x,")") else paste0("100*",call(if(fr) "LOI.NORMALE.STANDARD.N" else "NORM.S.DIST",x,"1"))
  sqrtExpr <- function(x) call(if(isR) "sqrt" else if(fr) "RACINE" else "SQRT",x)
  add <- function(label,variable,expr) {
    if(!isR && (nrow(rows)>=16384L || nchar(expr)>8000L)) stop(gettext("Formula exceeds spreadsheet limits; use R."))
    loc <- if(isR) variable else .glmExportCell(nrow(rows)+1L)
    rows <<- rbind(rows,data.frame(component=label,location=loc,formula=if(isR) paste0(loc," <- ",expr) else paste0("=",expr),stringsAsFactors=FALSE))
    loc
  }
  labels <- c(gettext("Conditional percentile"),if(spec$discrete) gettext("Conditional mid-percentile"))
  # The input order is fixed by .glmExportFormulas. Use positions instead of
  # labels, so predictor names identical to output labels cannot collide.
  pos <- 1L; y <- rows$location[pos]
  getDesign <- function(names) vapply(names,function(name) {
    if(name=="(Intercept)") return("1")
    pos <<- pos+1L; rows$location[pos]
  },character(1))
  x <- getDesign(designNames)
  if(hasOffset) pos <- pos+1L
  z <- if(spec$variable) getDesign(dispersionNames) else if(!spec$discrete) "1" else character()
  n <- if(fam=="binomial") {pos <- pos+1L; rows$location[pos]} else "1"
  w <- if(precisionWeighted) {pos <- pos+1L; rows$location[pos]} else "1"
  # Output labels are taken after the input rows to avoid name collisions.
  getLoc <- function(label) { i <- which(rows$component==gettext(label) & seq_len(nrow(rows))>pos); rows$location[i[1L]] }
  source <- vapply(labels,function(label) {i <- which(rows$component==label & seq_len(nrow(rows))>pos); rows$location[i[1L]]},character(1))
  eta <- getLoc("Linear predictor")
  lp <- if(spec$discrete) "0" else if(spec$variable) getLoc("Log dispersion") else paste0("(",num(spec$theta[spec$p+1L]),")")
  phi <- if(spec$discrete) "1" else if(spec$variable) getLoc("Conditional dispersion") else num(exp(spec$theta[spec$p+1L]))
  p <- spec$p; ib <- seq_len(p); ig <- if(spec$discrete) integer() else seq.int(p+1L,length(spec$theta))
  # Quadratic/bilinear form, embedded as one expression for ordinary models.
  # Chunk only when needed to respect Excel's formula length limit.
  form <- function(a,b,V,symmetric=FALSE,variable) {
    terms <- character()
    for(i in seq_along(a)) for(j in seq_along(b)) {
      if(symmetric && j<i) next
      v <- V[i,j]*if(symmetric && j!=i) 2 else 1
      if(v==0) next
      terms <- c(terms,paste(c(paste0("(",num(v),")"),a[i],b[j])[c(TRUE,a[i]!="1",b[j]!="1")],collapse="*"))
    }
    if(!length(terms)) return("0")
    if(isR || nchar(paste(terms,collapse="+"))<=7000L) return(paste(terms,collapse="+"))
    chunks <- split(terms,ceiling(cumsum(nchar(terms)+1L)/6000))
    paste(vapply(seq_along(chunks),function(i) add(gettext("Variance subtotal"),paste0(variable,"_",i),paste(chunks[[i]],collapse="+")),character(1)),collapse="+")
  }
  ve <- add(gettext("Variance of linear predictor"),"var_eta",form(x,x,spec$V[ib,ib,drop=FALSE],TRUE,"ve"))
  vl <- cv <- "0"
  if(!spec$discrete) {
    vl <- add(gettext("Variance of log dispersion"),"var_log_phi",form(z,z,spec$V[ig,ig,drop=FALSE],TRUE,"vl"))
    if(any(spec$V[ib,ig,drop=FALSE]!=0)) cv <- add(gettext("Covariance of predictors"),"cov_eta_log_phi",form(x,z,spec$V[ib,ig,drop=FALSE],FALSE,"cv"))
  }
  h <- num(1e-5)
  # Reuse the family-specific CDF and inverse link already used by the point
  # export. The synthetic design has only eta and log(phi) as predictors.
  if(!(fam=="gaussian" && link=="identity")) {
    block <- .glmExportFormulas(c(0,1),c("(Intercept)","__eta__"),link,fam,
      precisionWeighted=precisionWeighted,format=format,
      gamma=if(!spec$discrete) c(0,1),dispersionNames=if(!spec$discrete) c("(Intercept)","__log_phi__"))
    if(isR) {
      code <- block$formula[grepl(" <- ",block$formula,fixed=TRUE)&!grepl(" <- NA_real_$",block$formula)]
      fn <- add(gettext("Conditional CDF function"),"ci_cdf",paste0("function(x2,z2,y,n,w) {",paste(code,collapse="; "),"; c(",paste(block$location[match(labels,block$component)],collapse=","),")}"))
      scoreAt <- function(e,l,i) paste0(fn,"(",paste(c(e,l,y,n,w),collapse=","),")[",i,"]")
    } else {
      # Inline the synthetic spreadsheet formulas, materialising only long
      # intermediate expressions (notably the inverse Gaussian tail).
      replaceRefs <- function(expr,mapping) {
        hit <- gregexpr("(?<![A-Za-z0-9_.])[A-Z]+2(?![A-Za-z0-9_.])",expr,perl=TRUE)
        tok <- regmatches(expr,hit)[[1L]]; change <- tok %in% names(mapping)
        tok[change] <- unname(mapping[tok[change]]); regmatches(expr,hit) <- list(tok); expr
      }
      scoreBlock <- function(e,l) {
        input <- c(y,e,if(!spec$discrete) l,if(fam=="binomial") n,if(precisionWeighted) w)
        mapping <- setNames(input,block$location[seq_along(input)])
        for(j in which(startsWith(block$formula,"="))) {
          label <- block$component[j]
          expr <- if(label==gettext("Linear predictor")) e else if(label==gettext("Log dispersion")) l else
            replaceRefs(substring(block$formula[j],2L),mapping)
          if(nchar(expr)>2000L) expr <- add(gettext("CDF intermediate"),"",expr)
          mapping[block$location[j]] <- paste0("(",expr,")")
        }
        unname(mapping[block$location[match(labels,block$component)]])
      }
      # Reuse the same four CDF evaluations for CDF and mid-CDF gradients.
      em <- scoreBlock(paste0("(",eta,"-",h,")"),lp)
      ep <- scoreBlock(paste0("(",eta,"+",h,")"),lp)
      if(!spec$discrete) {
        lm <- scoreBlock(eta,paste0("(",lp,"-",h,")"))
        lp1 <- scoreBlock(eta,paste0("(",lp,"+",h,")"))
      }
    }
  }
  for(i in seq_along(labels)) {
    normal <- normInv(source[i])
    if(fam=="gaussian" && link=="identity") {
      ge <- paste0("-1/",sqrtExpr(paste0(phi,"/",w)))
      gl <- paste0("-",normal,"/2")
    } else {
      derivative <- function(plus,minus) paste0("(",normInv(plus),"-",normInv(minus),")/(2*",h,")")
      if(isR) {
        ge <- derivative(scoreAt(paste0(eta,"+",h),lp,i),scoreAt(paste0(eta,"-",h),lp,i))
        if(!spec$discrete) gl <- derivative(scoreAt(eta,paste0(lp,"+",h),i),scoreAt(eta,paste0(lp,"-",h),i))
      } else {
        ge <- derivative(ep[i],em[i]); if(!spec$discrete) gl <- derivative(lp1[i],lm[i])
      }
      ge <- add(gettext("CDF gradient: mean predictor"),paste0("grad_eta_",i),ge)
      if(!spec$discrete) gl <- add(gettext("CDF gradient: log dispersion"),paste0("grad_log_phi_",i),gl)
    }
    variance <- paste0("(",ge,")^2*",ve)
    if(!spec$discrete) {
      variance <- paste0(variance,"+(",gl,")^2*",vl)
      if(cv!="0") variance <- paste0(variance,"+2*(",ge,")*(",gl,")*",cv)
    }
    se <- add(gettext("Normal-score SE"),paste0("delta_se_",i),sqrtExpr(call(if(isR) "max" else "MAX","0",variance)))
    margin <- paste0(num(stats::qnorm((1+level)/2)),"*",se)
    limits <- c(normCDF(paste0(normal,"-",margin)),normCDF(paste0(normal,"+",margin)))
    lab <- if(i==1L) gettext("Percentile CI") else gettext("Mid-percentile CI")
    var <- if(i==1L) "percentile_ci" else "mid_percentile_ci"
    if(isR) add(lab,var,paste0("c(",paste(limits,collapse=","),")")) else for(s in 1:2) add(paste0(lab,c(gettext(" lower"),gettext(" upper"))[s]),"",limits[s])
  }
  rows
}

# Fixed-design simulation envelope for the *classical* fitted GLM. Refit
# and recompute randomized quantile residuals in every simulated sample.
.glmQQEnvelopeData <- function(fit,fam,B=199L,seed=42L,level=.95,type="pointwise",residualType="quantile") {
  d <- .glmDiagnosticData(fit); n <- length(d$y)
  if (!isTRUE(fit$converged) || d$rank!=ncol(d$x) || d$df<=0 || any(fit$prior.weights<=0) ||
      B<99L || B>1999L || B!=as.integer(B) || !is.finite(level) || level<=0 || level>=1 || as.double(B)*n>1e7)
    stop(gettext("Invalid envelope settings or model; reduce simulations for large samples."))
  discrete <- fam %in% c("binomial","bernoulli","poisson")
  if(fam %in% c("bernoulli","poisson") && any(d$w!=1)) stop(gettext("Unit weights are required."))
  if(fam=="binomial" && (any(d$w!=round(d$w)) || any(abs(d$y*d$w-round(d$y*d$w))>1e-6))) stop(gettext("Integer binomial counts are required."))
  phi <- if(discrete) 1 else summary(fit)$dispersion
  .glmDistributionValidate(fam,d$mu,phi,d$w)
  old <- if(exists(".Random.seed",.GlobalEnv,inherits=FALSE)) get(".Random.seed",.GlobalEnv) else NULL
  on.exit(if(!is.null(old)) assign(".Random.seed",old,.GlobalEnv) else if(exists(".Random.seed",.GlobalEnv,inherits=FALSE)) rm(".Random.seed",envir=.GlobalEnv),add=TRUE)
  set.seed(seed)
  residual <- function(y,mu,phi) {
    if(residualType=="pearson") return(sort((y-mu)*sqrt(d$w/(phi*d$family$variance(mu)))))
    if(residualType=="deviance") return(sort(sign(y-mu)*sqrt(pmax(0,d$family$dev.resids(y,mu,d$w))/phi)))
    if(fam=="binomial") y <- round(y*d$w)
    hi <- .glmNormDistribution(fam,mu,phi,d$w,y=y)
    if(discrete) {
      lo <- .glmNormDistribution(fam,mu,phi,d$w,y=y-1)
      hi <- stats::runif(n,lo,hi)
    }
    sort(stats::qnorm(pmin(1-1e-15,pmax(1e-15,hi))))
  }
  observed <- residual(d$y,d$mu,phi)
  if(length(observed)!=n || any(!is.finite(observed))) stop(gettext("Non-finite observed residuals."))
  one <- function() {
    mu <- d$mu; w <- d$w
    y <- switch(fam,gaussian=stats::rnorm(n,mu,sqrt(phi/w)),gamma=stats::rgamma(n,w/phi,scale=mu*phi/w),
      inverseGaussian=statmod::rinvgauss(n,mean=mu,dispersion=phi/w),poisson=stats::rpois(n,mu),bernoulli=stats::rbinom(n,1,mu),binomial=stats::rbinom(n,w,mu)/w)
    m <- .glmTrainingFit(d,rep(TRUE,n),y,fam)
    pred <- .glmMatrixPrediction(m,d$family,d$x,d$offset)
    r <- residual(y,pred$mu,pred$phi)
    if(length(r)!=n || any(!is.finite(r))) stop("Invalid residuals")
    r
  }
  sim <- Filter(Negate(is.null),lapply(seq_len(B),function(i) tryCatch(one(),error=function(e) NULL)))
  if(length(sim)<ceiling(.95*B)) stop(gettext("Too many failed simulation refits; envelope withheld."))
  mat <- do.call(cbind,sim); center <- rowMeans(mat)
  if(type=="global") {
    s <- apply(mat,1L,stats::sd)
    if(any(!is.finite(s)|s<=0)) stop(gettext("Simultaneous envelope has zero simulated variance."))
    crit <- stats::quantile(apply(abs((mat-center)/s),2L,max),level,names=FALSE,type=1L)
    lower <- center-crit*s; upper <- center+crit*s
  } else {
    b <- apply(mat,1L,stats::quantile,probs=c((1-level)/2,(1+level)/2),names=FALSE)
    lower <- b[1L,]; upper <- b[2L,]
  }
  data.frame(x=stats::qnorm(stats::ppoints(n)),y=observed,center=center,lower=lower,upper=upper)
}

.glmFillQQEnvelope <- function(model,options) {
  fam <- if(options[["family"]]=="bernoulli") "bernoulli" else .glmNormFamily(model)
  level <- .glmOption(options,"glmQQEnvelopeLevel",.95); type <- .glmOption(options,"glmQQEnvelopeType","pointwise")
  residualType <- "quantile"
  d <- .glmQQEnvelopeData(model,fam,.glmOption(options,"glmQQEnvelopeB",199L),.glmOption(options,"glmQQEnvelopeSeed",42L),level,type,residualType)
  label <- switch(residualType, pearson=gettext("Scaled Pearson residuals"), deviance=gettext("Scaled deviance residuals"), gettext("Randomised quantile residuals"))
  ggplot2::ggplot(d,ggplot2::aes(x=x,y=y)) +
    ggplot2::geom_ribbon(ggplot2::aes(ymin=lower,ymax=upper),fill="grey75",alpha=.5) +
    ggplot2::geom_abline(slope=1,intercept=0,linetype="dashed") +
    ggplot2::geom_line(ggplot2::aes(y=center),colour="grey40") + ggplot2::geom_point() +
    ggplot2::labs(x=gettext("Theoretical normal quantiles"),y=label,
      subtitle=if(type=="global") gettextf("%s%% approximate simultaneous simulation envelope",100*level) else gettextf("%s%% pointwise simulation envelope",100*level)) + jaspGraphs::themeJaspRaw()
}
#Brant test
.glmBrantTable <- function(jaspResults, dataset, options, ready, position) {
  if (!ready || !isTRUE(options[["brantTest"]]) || !is.null(jaspResults[["brantTable"]]))
    return()

  brantTable <- createJaspTable(title = gettext("Brant Test for Proportional Odds Assumption"))
  brantTable$dependOn(options = c("dependent", "modelTerms", "otherGlmModel", "brantTest", "weights", "offset",
                                  "family","link","interceptTerm"))
  brantTable$position <- position

  brantTable$addColumnInfo(name = "variable", title = "",      type = "string")
  brantTable$addColumnInfo(name = "chiSq",    title = "\u03A7\u00B2",    type = "number")
  brantTable$addColumnInfo(name = "df",       title = gettext("df"),    type = "integer")
  brantTable$addColumnInfo(name = "p",        title = gettext("p"),     type = "pvalue")
  brantTable$addFootnote(gettext("H0: The proportional odds (parallel lines) assumption holds."))

  jaspResults[["brantTable"]] <- brantTable

  models <- .glmComputeModel(jaspResults, dataset, options)
  fullModel <- models[["fullModel"]]

  # Error if no variables in model
  if (.isInterceptOnly(fullModel)) {
    brantTable$setError(gettext("The Brant test requires at least one predictor in the model."))
    return()
  }
  # Offset calculation not implemented
  if (options[["offset"]] != "") {
    brantTable$setError(gettext("The Brant test does not support offset terms."))
    return()
  }
  # Weights calculation not implemented
  if (options[["weights"]] != "") {
    brantTable$setError(gettext("The Brant test does not support weighted models."))
    return()
  }

  brantResult <- try(.glmBrantTest(fullModel, dataset, options),silent=TRUE)


  if (jaspBase::isTryError(brantResult)) {
    brantTable$setError(jaspBase::.extractErrorMessage(brantResult))
    return()
  }

  # Add warning if negative chi-squares detected. This can happen for e.g. very small samples
  # e.g. mtcars dataset, with gear~hp as model.
  if (any(brantResult$chiSq < 0, na.rm = TRUE)) {
    brantTable$addFootnote(gettext("Negative \u03A7\u00B2 statistics are computational artifacts. They indicate the estimated covariance matrix is not positive semi-definite or is ill-conditioned, often due to small samples or sparse data. Test results might be misleading."))
  }

  for (rowIndex in seq_len(nrow(brantResult))) {
    brantTable$addRows(list(
      variable = rownames(brantResult)[rowIndex],
      chiSq    = brantResult[rowIndex, "chiSq"],
      df       = brantResult[rowIndex, "df"],
      p        = brantResult[rowIndex, "p"]
    ))
  }
}

.glmQQEnvelopeOutput <- function(jaspResults,fit,options,position) {
  if(!isTRUE(options[["glmQQEnvelope"]])) return()
  box <- createJaspContainer(gettext("Q-Q Simulation Envelope")); box$position <- position
  box$dependOn(optionsFromObject=jaspResults[["modelSummary"]],options=c("glmQQEnvelope","glmQQEnvelopeLevel","glmQQEnvelopeType","glmQQEnvelopeResidual","glmQQEnvelopeB","glmQQEnvelopeSeed"))
  jaspResults[["diagnosticsContainer"]][["qqEnvelope"]] <- box
  .glmCreatePlotPlaceholder(box,index="plot",title=gettext("Classical GLM: Residual Q-Q Plot"))
  .glmInsertPlot(box[["plot"]],.glmFillQQEnvelope,model=fit,options=options)
}

# Cluster-robust output for the new independent cluster selector.
.glmMultiCluster <- function(fit,dataset,options) {
  groups <- unique(as.character(unlist(options[["glmClusters"]])))
  groups <- groups[nzchar(groups)]
  if (!length(groups)) stop(gettext("Choose at least one clustering variable."))
  data <- .glmAlignedData(fit,dataset)
  if (!all(groups %in% names(data))) stop(gettext("Some selected cluster identifiers are unavailable."))
  .plusClusterCovariance(fit,data[,groups,drop=FALSE])
}

.glmMultiClusterResult <- function(fit,dataset,options) {
  # The state is invalidated by changes in cluster selection and the fitted GLM.
  stored <- attr(fit,"plusClusterResult",exact=TRUE)
  if (inherits(stored,"error")) stop(conditionMessage(stored))
  if (!is.null(stored)) return(stored)
  .glmMultiCluster(fit,dataset,options)
}

.glmMultiClusterOutput <- function(jaspResults,fit,dataset,options) {
  if (.glmOption(options,"glmCovariance","model")!="multiCluster" || !is.null(jaspResults[["clusterRobust"]])) return(invisible(NULL))
  box <- createJaspContainer(gettext("Cluster-robust inference"))
  box$position <- 19L
  box$dependOn(optionsFromObject=jaspResults[["modelSummary"]],options=c("glmCovariance","glmClusters"))
  jaspResults[["clusterRobust"]] <- box
  tryCatch({
    s <- .glmMultiClusterResult(fit,dataset,options)
    tab <- createJaspTable(gettext("Cluster dimensions")); box[["clusters"]] <- tab
    .glmAddData(tab,data.frame(dimension=names(s$counts),clusters=unname(s$counts)),c(gettext("Grouping factor"),gettext("Number of clusters")))
    tab$addFootnote(gettextf("Fitted observations: %d. HC1 covariance with cluster-count correction. Inference uses asymptotic Wald reference distributions.",stats::nobs(fit)))
    if(s$few) tab$addFootnote(gettext("At least one dimension has fewer than 30 clusters. This heuristic flags possible unreliability with few or unbalanced clusters; it does not establish a validity threshold."))
    tab$addFootnote(gettext("Working distribution, individual percentiles, predictive intervals, residual diagnostics and likelihood-based criteria are not made cluster-robust by this covariance. Independence-based significance tests must not be interpreted as robust."))
    w <- .plusClusterWaldTerms(fit,s$vcov)
    if(!is.null(w)) {
      t <- createJaspTable(gettext("Joint Wald tests of coefficient blocks")); box[["terms"]] <- t
      .glmAddData(t,w,c(gettext("Term"),"df",gettext("Chi-square"),"p"),"p")
      t$addFootnote(gettext("Each test sets the design columns of its term jointly to zero, conditional on the other columns. Interpretation depends on coding and interactions. Singular covariance blocks are not tested."))
    }
  },error=function(e) box$setError(conditionMessage(e)))
  invisible(NULL)
}
