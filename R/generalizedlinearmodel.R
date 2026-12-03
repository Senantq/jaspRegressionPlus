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

#still to do: multinomial, ordinal, negative binomial, quasi

GeneralizedLinearModelInternal <- function(jaspResults, dataset = NULL, options, ...) {
  if (options[["family"]] == "binomial") {
    ready <- (options[["dependent"]] != "" && options[["weights"]] != "")
    
  } else {
    ready <- options[["dependent"]] != ""
  }
  
  if (ready) {
    dataset <- .glmReadData(dataset, options)
    .glmCheckDataErrors(dataset, options)
  }
  
  #output tables
  .glmModelSummaryTable(jaspResults, dataset, options, ready, position = 1)
  .glmModelFitTable(    jaspResults, dataset, options, ready, position = 2)
  .glmEstimatesTable(   jaspResults, dataset, options, ready, position = 3)
  if (options$family == "other") return()
  
  # fitted model equations and conditional distribution
  .glmEquationTable(    jaspResults, dataset, options, ready, position = 4)
  .glmDistributionTable(jaspResults, dataset, options, ready, position = 5)
  
  .glmPercentileTable(jaspResults, dataset, options, ready, position = 6)

  #diagnostic tables and plots
  .glmDiagnostics(jaspResults, dataset, options, ready, position = 7)
  
  #estimated marginal means table and contrast analysis
  .glmEmm(jaspResults, dataset, options, ready, position = 8)
  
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
  
  return(
    excludeNaListwise(dataset, columns = c(numericVars, factorVars, dependentVar, recursive = TRUE))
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
  
  dependList <- c("dependent", "family", "link", "modelTerms", "interceptTerm", "weights", "offset", "otherGlmModel")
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
    
    # compare the nested models (null vs full) with a likelihood ratio test, or an F-test if the dispersion is estimated
    if (.glmUsesFTest(options)) {
      testType <- "F"
      pvalName <- "Pr(>F)"
      jaspResults[["modelSummary"]]$addFootnote(gettextf("The F-test uses df and the residual df of %s as its degrees of freedom.", "H₁"))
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
  if (!is.null(jaspResults[["modelFit"]]) || (!options[["devianceGoodnessOfFit"]] & !options[["pearsonGoodnessOfFit"]])) {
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
  
  if (options[["otherGlmModel"]] == "firthLogistic") {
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
  
  if (options[["devianceGoodnessOfFit"]]) {
    jaspResults[["modelFitTable"]]$addRows(
      list(gofType = "Deviance",
           gof     = dev,
           dof     = dof,
           pval    = pchisq(dev,
                            df=dof,
                            lower.tail=FALSE))
    )
  }
  
  if (options[["pearsonGoodnessOfFit"]]) {
    jaspResults[["modelFitTable"]]$addRows(
      list(gofType = "Pearson",
           gof     = pearson,
           dof     = dof,
           pval    = pchisq(pearson,
                            df=dof,
                            lower.tail=FALSE))
    )
  }
}

# GLM estimates table
.glmEstimatesTable <- function(jaspResults, dataset, options, ready, position) {
  if (!options[["coefficientEstimate"]] || !is.null(jaspResults[["estimatesTable"]]))
    return()
  
  estimatesTable <- createJaspTable(gettext("Coefficients"))
  estimatesTable$dependOn(optionsFromObject   = jaspResults[["modelSummary"]],
                          options             = c("coefficientEstimate", "coefficientCi", "coefficientCiLevel"))
  estimatesTable$position <- position
  estimatesTable$showSpecifiedColumnsOnly <- TRUE
  
  if (options[["family"]] %in% c("bernoulli", "binomial", "poisson", "other"))
    testStat <- "z"
  else
    testStat <- "t"
  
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
  
  rowNames <- rownames(modelSummary)
  
  if (options[["coefficientCi"]]) {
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
      "The following coefficients are aliased and omitted: %s. The displayed predictor is equivalent on the fitted design; predictions for new data require estimability.",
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
  equationTable$addFootnote(paste(gettext("μᵢ = E[Yᵢ | Xᵢ]; X and β are column vectors in matching order."),
                                  .glmEquationPrecisionNote()))

  if (hasOffset)
    equationTable$addFootnote(gettextf("o denotes the offset '%s', with a fixed coefficient of 1. Conditional quantities are also conditional on this offset.", options[["offset"]]))
  if (family(fit)$link == "sqrt")
    equationTable$addFootnote(gettext("The square-root link is defined on the non-negative branch of the linear predictor."))
  if (!isTRUE(fit$converged))
    equationTable$addFootnote(gettext("The fitting algorithm did not converge; interpret these estimates with caution."))
  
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
        paste0(codingLevels[i], " = (", paste(.glmEquationNumber(coding[i, ]), collapse = ", "), ")"), character(1))
      equationTable$addFootnote(gettextf("Factor '%1$s': contrast rows by level: %2$s.",
                                         factorName, paste(codingRows, collapse = "; ")))
    }
  }
  
  if (options[["family"]] == "bernoulli")
    equationTable$addFootnote(gettextf("%1$s level '%2$s' coded as class 1.",
                                       options[["dependent"]], levels(dataset[[options[["dependent"]]]])[2]))
  if (options[["family"]] == "binomial")
    equationTable$addFootnote(gettext("The conditional mean is the probability of success, i.e. the expected proportion of successes."))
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

  dispersionR <- if (discrete) "1" else
    .glmEquationNumber(phi)
  if (precisionWeighted)
    dispersionR <- paste0("(", dispersionR, "/w)")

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

  rCDF <- switch(familyName,
    gaussian = paste0("pnorm(y, mean = mu, sd = sqrt(", dispersionR, "))"),
    bernoulli = "pbinom(y, 1, mu)",
    binomial = "pbinom(k, n, mu)",
    poisson = "ppois(y, mu)",
    gamma = paste0("pgamma(y, shape = 1/", dispersionR,
                   ", scale = ", dispersionR, " * mu)"),
    inverseGaussian = paste0("statmod::pinvgauss(y, mean = mu, dispersion = ",
                             dispersionR, ")"))

  components <- c(gettext("Conditional CDF"),
                  gettext("Percentile"),
                  gettext("R code"))
  equations <- c(.glmMath(paste0(r"{\displaystyle }", cdfTex, "=", expression)),
                 .glmMath(paste0(r"{C_i=100\,}", cdfTex)),
                 paste0("100 * ", rCDF))

  if (discrete) {
    rMid <- switch(familyName,
      bernoulli = "pbinom(y - 1, 1, mu) + 0.5 * dbinom(y, 1, mu)",
      binomial = "pbinom(k - 1, n, mu) + 0.5 * dbinom(k, n, mu)",
      poisson = "ppois(y - 1, mu) + 0.5 * dpois(y, mu)")
    components <- c(components, gettext("Mid-percentile"),
                    gettext("R code (mid)"))
    equations <- c(equations,
                   .glmMath(paste0(r"{C_i^{\mathrm{mid}}=100\left[\hat{F}_i(}", argumentTex, r"{-1)+\tfrac12\hat{P}_i(}",
                                   if (grouped) "K_i" else "Y_i", "=", argumentTex, r"{)\right]}")),
                   paste0("100 * (", rMid, ")"))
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
    tab$addFootnote(paste(if (fam == "gaussian") gettext("φ is the unit-weight variance (Pearson estimate).") else gettext("φ is the Pearson dispersion estimate."), .glmEquationPrecisionNote()))
  if (!settings$discrete && (!validPhi || phi == 0))
    tab$addFootnote(gettext("A positive finite dispersion is required for a non-degenerate continuous distribution."))
  if (settings$grouped)
    tab$addFootnote(gettextf("n: number of trials ('%s'); K: success count; Y: proportion. Variance also conditions on n.", options[["weights"]]))
  if (settings$hasWeights && !settings$grouped)
    tab$addFootnote(gettextf("w: positive prior weight ('%s').", options[["weights"]]))
  if (settings$precisionWeighted)
    tab$addFootnote(gettext("The weighted distribution assumes relative-precision weights; frequency and sampling weights may differ."))
  if (settings$weightedDiscrete)
    tab$addFootnote(gettext("The distribution and conditional variance refer to a single response; working variance uses prior weights."))
  if (fam == "bernoulli")
    tab$addFootnote(gettextf("%1$s level '%2$s' coded as class 1.", options[["dependent"]], levels(dataset[[options[["dependent"]]]])[2]))
  if (!is.null(fit$offset))
    tab$addFootnote(gettext("Conditional quantities also condition on the offset."))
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
    gettext("k: observed success count (n × y); n: trials; mu: fitted success probability.")
  else gettext("y: observed score; mu: fitted conditional mean.")
  if (settings$precisionWeighted)
    responseNote <- paste(responseNote, gettext("w: positive prior weight."))
  tab$addFootnote(paste(responseNote, gettext("Percentiles use fitted parameters.")))
  if (settings$discrete)
    tab$addFootnote(gettext("Mid-percentiles assign half the probability mass at the observed score."))
  if (settings$grouped)
    tab$addFootnote(gettextf("n: trials ('%s').", options[["weights"]]))
  if (!settings$discrete)
    tab$addFootnote(.glmEquationPrecisionNote())
  if (fam %in% c("gaussian", "inverseGaussian"))
    tab$addFootnote(gettext("Φ: standard normal CDF."))
  if (fam == "gamma")
    tab$addFootnote(gettext("P(a,x): regularised lower incomplete gamma function; CDF = 0 for y ≤ 0."))
  if (fam == "inverseGaussian")
    tab$addFootnote(gettext("CDF = 0 for y ≤ 0; use statmod for numerical evaluation."))
  if (settings$precisionWeighted)
    tab$addFootnote(gettext("Percentiles assume relative-precision weights."))
  if (settings$weightedDiscrete)
    tab$addFootnote(gettext("Percentiles refer to a single unit-level response."))
  if (fam == "bernoulli")
    tab$addFootnote(gettextf("%1$s level '%2$s' coded as class 1.", options[["dependent"]], levels(dataset[[options[["dependent"]]]])[2]))
  if (!isTRUE(fit$converged))
    tab$addFootnote(gettext("The fitting algorithm did not converge."))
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
  
  .glmPlotResQQ(jaspResults, dataset, options, ready, position = 5)
  
  .glmPlotResPartial(jaspResults, dataset, options, ready, position = 6)
  
  .glmPlotZVsEta(jaspResults, dataset, options, ready, position = 7)
  
  .glmOutlierTable(jaspResults, dataset, options, ready, position = 8, residType = "quantile")
  .glmOutlierTable(jaspResults, dataset, options, ready, position = 8, residType = "standardized deviance")
  .glmOutlierTable(jaspResults, dataset, options, ready, position = 8, residType = "studentized deviance")
  
  .glmInfluenceTable(jaspResults[["diagnosticsContainer"]],
                     jaspResults[["glmModels"]][["object"]][["fullModel"]],
                     dataset, options, ready, position = 9)
  
  .glmMulticolliTable(jaspResults, dataset, options, ready, position = 10)
  
  return()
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




.glmEmm <- function(jaspResults, dataset, options, ready, position) {
  
  if (!ready) return()
  
  emmContainer <- createJaspContainer(title = gettext("Estimated Marginal Means and Contrast Analysis"))
  emmContainer$position <- position
  jaspResults[["emmContainer"]] <- emmContainer
  
  .glmMarginalMeansTable(jaspResults, dataset, options, ready, position = 1)
  .glmContrastsTable(jaspResults, dataset, options, ready, position = 2)
  
  return()
}


# Estimated marginal means
.glmMarginalMeansTable <- function(jaspResults, dataset, options, ready, position) {
  
  if (!ready | (length(options[["marginalMeansVars"]]) == 0))
    return()
  
  if (!is.null(jaspResults[["emmContainer"]][["emmResults"]]))
    return()
  
  if (is.null(jaspResults[["glmModels"]]))
    return()
  
  glmFullModel <- jaspResults[["glmModels"]][["object"]][["fullModel"]]
  
  # deal with continuous predictors
  at <- NULL
  for (var in unlist(options[["marginalMeansVars"]])) {
    if (var %in% options[["covariates"]]) {
      at[[var]] <- c(mean(dataset[, var], na.rm = TRUE) + c(-1, 0, 1) * options[["marginalMeansSd"]] * sd(dataset[, var], na.rm = TRUE))
    }
  }
  
  # compute the results
  emm <- emmeans::emmeans(
    object  = glmFullModel,
    specs   = unlist(options[["marginalMeansVars"]]),
    at      = at,
    options = list(level  = options[["marginalMeansCiWidth"]]),
    type    = if (options[["marginalMeansResponse"]]) "response"
  )
  
  emmTable  <- as.data.frame(emm)
  if (options[["marginalMeansComparison"]])
    emmTest <- as.data.frame(emmeans::test(emm, null = options[["marginalMeansComparisonWith"]]))
  
  emmSummary <- createJaspTable(title = gettext("Estimated Marginal Means"))
  emmResults <- createJaspState()
  
  emmSummary$position <- position
  
  emmDependencies <- c("marginalMeansVars",
                       "marginalMeansCi",
                       "marginalMeansCiWidth",
                       "marginalMeansSd",
                       "marginalMeansComparison",
                       "marginalMeansComparisonWith",
                       "marginalMeansResponse")
  
  emmSummary$dependOn(optionsFromObject = jaspResults[["modelSummary"]],
                      options           = emmDependencies)
  emmResults$dependOn(optionsFromObject = jaspResults[["modelSummary"]],
                      options           = emmDependencies)
  
  
  for (variable in unlist(options[["marginalMeansVars"]])) {
    if (variable %in% options[["covariates"]])
      emmSummary$addColumnInfo(name = variable, title = variable, type = "number")
    else
      emmSummary$addColumnInfo(name = variable, title = variable, type = "string")
    
  }
  
  emmSummary$addColumnInfo(name = "estimate", title = gettext("Estimate"), type = "number")
  emmSummary$addColumnInfo(name = "se",       title = gettext("SE"),       type = "number")
  
  if (options[["marginalMeansCi"]]) {
    emmSummary$addColumnInfo(name = "lowerCI",  title = gettext("Lower"),    type = "number", overtitle = gettextf("%s%% CI", 100 * options[["marginalMeansCiWidth"]]))
    emmSummary$addColumnInfo(name = "upperCI",  title = gettext("Upper"),    type = "number", overtitle = gettextf("%s%% CI", 100 * options[["marginalMeansCiWidth"]]))
  }
  
  if (options[["marginalMeansComparison"]]) {
    emmSummary$addColumnInfo(name = "stat",   title = ifelse(colnames(emmTest)[ncol(emmTest) - 1] == "t.ratio", gettext("t"), gettext("z")), type = "number")
    emmSummary$addColumnInfo(name = "pval",   title = gettext("p"),         type = "pvalue")
    emmSummary$addFootnote(.emmMessageTestNull(options[["marginalMeansComparisonWith"]]), colNames = "pval")
  }
  
  jaspResults[["emmContainer"]][["emmSummary"]] <- emmSummary
  
  for (i in 1:nrow(emmTable)) {
    tempRow <- list()
    
    if (options[["marginalMeansContrast"]])
      tempRow$Level <- i
    
    
    for (variable in unlist(options[["marginalMeansVars"]])) {
      
      if (variable %in% options[["covariates"]])
        tempRow[variable] <- emmTable[i, variable]
      else
        tempRow[variable] <- as.character(emmTable[i, variable])
      
    }
    
    # the estimate is before SE (names change for GLM)
    tempRow$estimate <- emmTable[i, grep("SE", colnames(emmTable)) - 1]
    tempRow$se       <- emmTable[i, "SE"]
    
    if (options[["marginalMeansComparison"]]) {
      tempRow$stat <- emmTest[i, grep("ratio", colnames(emmTest))]
      tempRow$pval <- emmTest[i, "p.value"]
    }
    
    if (options[["marginalMeansCi"]]) {
      tempRow$lowerCI  <- emmTable[i, ncol(emmTable) - 1]
      tempRow$upperCI  <- emmTable[i, ncol(emmTable)]
    }
    
    
    
    emmSummary$addRows(tempRow)
  }
  
  if (length(emm@misc$avgd.over) != 0)
    emmSummary$addFootnote(.emmMessageAveragedOver(emm@misc$avgd.over))
  
  # add warning message
  emmSummary$addFootnote(ifelse(options[["marginalMeansResponse"]],
                                gettext("Results are on the response scale."),
                                gettext("Results are not on the response scale and might be misleading.")))
  
  object <- list(
    emm        = emm,
    emmTable   = emmTable
  )
  
  emmResults$object <- object
  jaspResults[["emmContainer"]][["emmResults"]] <- emmResults
  
  return()
}

# Contrast analysis
.glmContrastsTable <- function(jaspResults, dataset, options, ready, position) {
  
  
  if (!ready | (length(options[["marginalMeansVars"]]) == 0) | !options[["marginalMeansContrast"]])
    return()
  
  if (!is.null(jaspResults[["emmContainer"]][["contrastsTable"]]))
    return()
  
  if (is.null(jaspResults[["emmContainer"]][["emmResults"]]))
    return()
  
  emm       <- jaspResults[["emmContainer"]][["emmResults"]]$object$emm
  emmTable  <- jaspResults[["emmContainer"]][["emmResults"]]$object$emmTable
  
  
  emmContrastSummary <- createJaspTable(title = gettext("Contrasts"))
  
  emmContrastSummary$position <- position
  
  emmContrastSummary$dependOn(optionsFromObject = jaspResults[["emmContainer"]][["emmResults"]],
                              options           = c("contrasts", "marginalMeansPAdjustment", "marginalMeansContrast"))
  
  
  emmContrastSummary$addColumnInfo(name = "contrast", title = "",                  type = "string")
  emmContrastSummary$addColumnInfo(name = "estimate", title = gettext("Estimate"), type = "number")
  emmContrastSummary$addColumnInfo(name = "se",       title = gettext("SE"),       type = "number")
  emmContrastSummary$addColumnInfo(name = "df",       title = gettext("df"),       type = "number")
  emmContrastSummary$addColumnInfo(name = "stat",     title = gettext("z"),        type = "number")
  emmContrastSummary$addColumnInfo(name = "pval",     title = gettext("p"),        type = "pvalue")
  
  # Columns have been specified, show to user
  jaspResults[["emmContainer"]][["contrastsTable"]] <- emmContrastSummary
  
  selectedContrasts        <- options[["contrasts"]]
  selectedPvalueAdjustment <- options[["marginalMeansPAdjustment"]]
  
  selectedResponse         <- options[["marginalMeansResponse"]]
  
  
  contrs <- list()
  for (cont in selectedContrasts[sapply(selectedContrasts, function(x) x$isContrast)]) {
    
    if (all(cont$values == 0))
      next
    
    contrs[[cont$name]] <- unname(sapply(cont$values, function(x) eval(parse(text = x))))
    
  }
  
  if (length(contrs) == 0)
    return()
  
  # take care of the scale
  if (selectedResponse) {
    emmContrast <- try(
      as.data.frame(
        emmeans::contrast(
          emmeans::regrid(emm),
          contrs,
          adjust = selectedPvalueAdjustment
        )
      )
    )
  } else {
    emmContrast <- try(
      as.data.frame(
        emmeans::contrast(
          emm,
          contrs,
          adjust = selectedPvalueAdjustment
        )
      )
    )
  }
  
  if (jaspBase::isTryError(emmContrast)) {
    emmContrastSummary$setError(emmContrast)
    return()
  }
  
  # fix the title name if there is a t-stats
  if (colnames(emmContrast)[5] == "t.ratio")
    emmContrastSummary$setColumnTitle("stat", gettext("t"))
  
  tempEstName <- colnames(emmContrast)[ncol(emmContrast) - 4]
  
  if (tempEstName == "odds.ratio")
    emmContrastSummary$setColumnTitle("estimate", gettext("Odds Ratio"))
  else if (tempEstName == "ratio")
    emmContrastSummary$setColumnTitle("estimate", gettext("Ratio"))
  else if (tempEstName == "estimate")
    emmContrastSummary$setColumnTitle("estimate", gettext("Estimate"))
  else
    emmContrastSummary$setColumnTitle("estimate", tempEstName)
  
  
  for (i in 1:nrow(emmContrast)) {
    
    tempRow <- list(
      contrast =  names(contrs)[i],
      estimate =  emmContrast[i, ncol(emmContrast) - 4],
      se       =  emmContrast[i, "SE"],
      df       =  emmContrast[i, "df"],
      stat     =  emmContrast[i, ncol(emmContrast) - 1],
      pval     =  emmContrast[i, "p.value"]
    )
    
    emmContrastSummary$addFootnote(.messagePvalAdjustment(selectedPvalueAdjustment), colNames = "pval")
    
    if (!selectedResponse)
      emmContrastSummary$addFootnote(gettext("Results are on the response scale."))
    else
      emmContrastSummary$addFootnote(gettext("Results are not on the response scale and might be misleading."))
    
    emmContrastSummary$addRows(tempRow)
  }
  
  return()
}

