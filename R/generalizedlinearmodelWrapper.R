#
# Copyright (C) 2013-2025 University of Amsterdam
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

# This is a generated file. Don't change it!

#' Generalized Linear Model
#'
#' A generalized linear model (GLM) is a flexible extension of ordinary linear regression. A widely used GLM is binary logistic regression. Generally speaking, a GLM consists of a random component and a systematic component:
#'  The random component specifies an appropriate probability distribution for the response variable. For example, a binomial distribution is appropriate for proportions of a total.
#'  The systematic component specifies how the explanatory variables relate to the mean of the response. For example, in binary logistic regression, the logit link function is used to map the responses (i.e. probabilities) to the linear combination of predictors (i.e. linear predictor).
#' ## Family and link
#' The following table summarizes the available distributions, also called families, and link functions, as well as the suitable type of response data. The asterisk * indicates the canonical/default link function for a specific family.
#'
#' - Bernoulli
#' 	- Links: Logit*, Probit, Cauchit, Complementary log-log, log.
#' 	- Response type: Proportions, counts.
#' - Binomial
#' 	- Links: Logit*, Probit, Cauchit, Complementary Log-Log, Log.
#' 	- Response type: Proportions, counts.
#' - Gaussian
#' 	- Links: Identity*, Log, Inverse.
#' 	- Response type: Continuous.
#' - Gamma
#' 	- Links: Identity, Log, Inverse*.
#' 	- Response type: Positive continuous.
#' - Inverse Gaussian
#' 	- Links: Identity, Log, Inverse, 1/mu^2*.
#' 	- Response type: Positive continuous.
#' - Poisson
#' 	- Identity, Log*, Square-root.
#' 	- Response type: Counts.
#' ## Assumptions
#' - Lack of outliers: All responses were generated from the same process, so that the same model is appropriate for all the observations.
#' - Independence: The responses are independent of each other.
#' - Distribution: The responses come from the specified EDM.
#' - Link function: The correct link function is used.
#' - Linearity: All important explanatory variables are included, and each explanatory variable is included in the linear predictor on the correct scale.
#' - Variance function: The correct variance function is used.
#' - Dispersion parameter: The dispersion parameter is constant.
#' ## Input
#'
#' @param glmDependenceMaxLag Maximum lag for the descriptive residual dependence plot and table.
#' @param coefficientCi, Provide the confidence intervals around the parameter estimates. The level of the confidence intervals can be specified (default is 95%).
#'    Defaults to \code{FALSE}.
#' @param coefficientEstimate, Selected by default. This gives a table summarizing the model's parameter estimates, standard error around the parameter estimates, the test statistic (t or z), and the p-value.
#'    Defaults to \code{TRUE}.
#' @param covarianceRatio, The degree to which a case influences the variance of the regression parameters. Indicated in the table when the covariance ratio is greater than 3 * k/(n-k).
#'    Defaults to \code{FALSE}.
#' @param covariates, Quantitative variables, such as age, height and IQ.
#' @param dependent, The response variable.
#' @param devianceGoodnessOfFit, Reports the residual deviance. The chi-square p-value is available only when the count-model approximation is appropriate.
#'    Defaults to \code{FALSE}.
#' @param devianceResidualQqPlot, Displays a Q-Q plot of the standardized deviance residuals.
#'    Defaults to \code{FALSE}.
#' @param devianceResidualVsFittedPlot, Displays a scatter plot of the standardized deviance residuals against the fitted values (with constant-information scale transformations).
#'    Defaults to \code{FALSE}.
#' @param devianceResidualVsPredictorPlot, Displays a scatter plot of the standardized deviance residuals against every predictor on its original scale.
#'    Defaults to \code{FALSE}.
#' @param dfbetas, The difference between a parameter estimated using all cases and estimated when one case is excluded. Indicated in the table when the absolute value of DFBETAS is greater than 1.
#'    Defaults to \code{FALSE}.
#' @param dffits, The difference between the predicted value for a case when the model is estimated including or excluding that case. Indicated in the table when the absolute value of DFFITS is greater than 3 * sqrt(k/(n-k)).
#'    Defaults to \code{FALSE}.
#' @param distributionTable, Display the conditional distribution and its estimated variance.
#'    Defaults to \code{FALSE}.
#' @param equationTable, Display the fitted model in vector notation on the link and response scales.
#'    Defaults to \code{FALSE}.
#' @param factors, Qualitative variables, such as gender and group memberships.
#' @param family, Distribution of the response variable:
#' @param formulaExport, Display executable formulas with fitted coefficients and dispersion for new observations.
#'    Defaults to \code{FALSE}.
#' @param glmCompareCV, Uses the fold, repetition and seed settings in Predictive Validation.
#'    Defaults to \code{FALSE}.
#' @param glmCovariance Robust covariance affects coefficient and effect inference, not the fitted distribution or likelihood tests.
#' @param glmCluster Legacy single cluster variable.
#' @param glmClusters Independent selection of one to four cluster identifiers for the multiCluster method.
#' @param glmCustomPlot, Add styling expressions to the existing plot. Only supported ggplot2 styling calls and literal arguments are accepted; general R scripts are not executed. Ctrl+Enter applies the code.
#'    Defaults to \code{FALSE}.
#' @param glmDiagnosticsPage, Switch between option groups. Selected diagnostics remain active.
#' @param glmStandardMean, Target mean of the standard score.
#' @param glmStandardSD, Strictly positive target standard deviation of the standard score.
#' @param glmAssumptionSummary, Display analytical conditional assumption diagnostics.
#' @param glmAssumptionAlpha, Significance threshold for calibrated diagnostics.
#' @param glmDispersionCheck, Calibrate conditional-distribution, mean, dispersion and zero-frequency discrepancies using shared classical GLM bootstrap refits.
#'    Defaults to \code{FALSE}.
#' @param glmEffectsScale, Independent of the estimated marginal means display. Response-scale effects average predictions on the response scale over the reference grid.
#' @param glmEmmAverageResponse, Applies when response-scale estimated marginal means are selected. Otherwise, average on the link scale and then apply the inverse link.
#'    Defaults to \code{FALSE}.
#' @param glmEmmPairwise, Compare levels separately for each combination of the other selected variables. Contrasts are differences on the selected scale.
#'    Defaults to \code{FALSE}.
#' @param glmEmmSlopes, Estimate slopes at the selected reference-grid values on the selected effects scale.
#'    Defaults to \code{FALSE}.
#' @param glmExplainedDeviance, Relative reduction in deviance from the displayed reference model to the full model.
#'    Defaults to \code{TRUE}.
#' @param glmExportIndividualCI, Compact model-based delta formulas using the confidence level in Normative Assessment.
#'    Defaults to \code{FALSE}.
#' @param glmIndividualNorm, Enter predictor values in the order shown in the input table, separated by semicolons. Use exact factor labels and decimal points.
#'    Defaults to \code{FALSE}.
#' @param glmLinkEffects, Exponentiate coefficients for log, logit and complementary log-log links. For other links use response-scale differences or slopes.
#'    Defaults to \code{FALSE}.
#' @param glmNormCases, Copyable table of in-sample centiles and normal-equivalent scores.
#'    Defaults to \code{FALSE}.
#' @param glmPercentileCI, Uncertainty of estimated quantiles, assuming independent observations and the fitted distribution. Not prediction intervals.
#'    Defaults to \code{FALSE}.
#' @param glmPercentilePlot, Use the axes, groups and panels of the model plot. Unselected factors are fixed at reference levels; covariates at means.
#'    Defaults to \code{FALSE}.
#' @param glmPlotJitterX, In predictor units, or in units of subgroup spacing for categorical predictors.
#' @param glmPlotJitterY, In response units.
#' @param glmPlotMode, Unselected covariates are held at their means. Response-scale averaging applies only when the vertical axis is on the response scale.
#' @param glmPlotTheme, Applies to the fitted model and conditional percentile plots. Diagnostic plots retain the JASP theme. Void hides axes and axis labels.
#' @param glmPlotViolins, Observed score densities for a categorical horizontal axis, excluding Bernoulli responses. These are descriptive, not model-based distributions.
#'    Defaults to \code{FALSE}.
#' @param glmQQEnvelope, Simulate from the classical GLM and refit each simulated data set. The simulated envelope is the reference for all residual types.
#'    Defaults to \code{FALSE}.
#' @param glmSaveCentiles, Save in-sample scores from the model selected for normative assessment. Excluded observations remain missing.
#'    Defaults to \code{FALSE}.
#' @param glmThemeBackground, R colour name or hexadecimal colour, or transparent.
#' @param glmThemeFont, Use sans, serif, mono or an installed font name. Font availability varies by platform.
#' @param glmThemePanel, R colour name or hexadecimal colour. Use a light background for dark plot elements.
#' @param glmVariableDispersion, Separate maximum-likelihood fit for Gaussian, Gamma and inverse Gaussian models. Select dispersion predictors. Existing GLM tables remain unchanged.
#'    Defaults to \code{FALSE}.
#' @param interceptTerm, Selected by default. This adds an intercept term to the model.
#'    Defaults to \code{TRUE}.
#' @param leverage, The influence of the observed value of the outcome variable over the predicted values. Indicated in the table when the leverage is greater than 3 * k/n.
#'    Defaults to \code{FALSE}.
#' @param mahalanobis, Measures the distance of cases from the mean(s) of the predictor variable(s).
#'    Defaults to \code{FALSE}.
#' @param marginalMeansCi, Width/level of the confidence interval for the estimated marginal means.
#'    Defaults to \code{FALSE}.
#' @param marginalMeansComparison, Value to which the estimated marginal means will be compared to. The default value is set to 0 and can be changed by the user.
#'    Defaults to \code{FALSE}.
#' @param marginalMeansContrast, Create a table for specifying contrasts based on the estimated marginal means. The row indices correspond to the 'Level' column in the estimated marginal means output table. Columns with variable names contain the (combinations of) variable levels for each estimated marginal mean. Columns named Contrast 1, 2, ... are used for specifying the contrasts. To set a contrast between two marginal means, enter -1 and 1 to the corresponding rows. Interactions can be tested by specifying differences between the changes in marginal means of one variable across levels of another variable.
#'    Defaults to \code{FALSE}.
#' @param marginalMeansPAdjustment, Only available when contrasts are specified. To correct for multiple comparison testing and avoid Type I errors, different methods for correcting the p-value are available:
#' @param marginalMeansResponse, Decide whether the estimated marginal means should be computed on the response scale or the untransformed linear scale. The former is selected by default.
#'    Defaults to \code{TRUE}.
#' @param marginalMeansVars, Variables for which the estimated marginal means will be computed.
#' @param partialResidualPlot, Displays partial residual plots across predictors.
#'    Defaults to \code{FALSE}.
#' @param pearsonGoodnessOfFit, Reports the sum of squared Pearson residuals. The chi-square p-value is available only when the count-model approximation is appropriate.
#'    Defaults to \code{FALSE}.
#' @param pearsonResidualQqPlot, Displays a Q-Q plot of the standardized Pearson residuals.
#'    Defaults to \code{FALSE}.
#' @param pearsonResidualVsFittedPlot, Displays a scatter plot of the standardized Pearson residuals against the fitted values (with constant-information scale transformations).
#'    Defaults to \code{FALSE}.
#' @param pearsonResidualVsPredictorPlot, Displays a scatter plot of the standardized Pearson residuals against every predictor on its original scale.
#'    Defaults to \code{FALSE}.
#' @param percentileTable, Display the conditional cumulative distribution function and percentile formulas.
#'    Defaults to \code{FALSE}.
#' @param predictionsSavedToData, Save the predictions of the most complex model as a new column in the data file
#'    Defaults to \code{FALSE}.
#' @param quantileResidualOutlierTable, Top n standardized quantile residuals.
#'    Defaults to \code{FALSE}.
#' @param quantileResidualQqPlot, Displays a Q-Q plot of the standardized quantile residuals.
#'    Defaults to \code{FALSE}.
#' @param quantileResidualVsFittedPlot, Displays a scatter plot of the standardized quantile residuals against the fitted values (with constant-information scale transformations).
#'    Defaults to \code{FALSE}.
#' @param quantileResidualVsPredictorPlot, Displays a scatter plot of the standardized quantile residuals against every predictor on its original scale.
#'    Defaults to \code{FALSE}.
#' @param residualCasewiseDiagnostic, Provides casewise diagnostics for residuals, displaying cases above a threshold based on standardized residuals (default: 3) or Cook's distance (default: 1), or displaying all cases.
#'    Defaults to \code{FALSE}.
#' @param residualStatistic, Displays descriptive statistics of the residuals and predicted values.
#'    Defaults to \code{FALSE}.
#' @param residualsSavedToData, Save the residuals of the most complex model as a new column in the data file.
#'    Defaults to \code{FALSE}.
#' @param residualsSavedToDataType, Choose the type of residual to be appended. Raw residuals are simply the differences between observation and model prediction, standardized residuals divide each residual by an estimate of its standard deviation (using rstandard()), whereas studentized residuals divide each residual by an unbiased estimate of its standard deviation computed by refitting the model without that observation  (using rstudent()).
#' \itemize{
#'   \item \code{"raw"}
#'   \item \code{"standard"}
#'   \item \code{"student"}
#' }
#' @param standardizedResidualOutlierTable, Top n standardized deviance residuals.
#'    Defaults to \code{FALSE}.
#' @param studentizedResidualOutlierTable, Top n studentized deviance residuals.
#'    Defaults to \code{FALSE}.
#' @param tolerance, Indicates how much of a predictor’s variance is not explained by other predictors.
#'    Defaults to \code{FALSE}.
#' @param vif, Variance inflation factor, which indicates how much variance of a predictor is inflated by multicollinearity among the predictor variables.
#'    Defaults to \code{FALSE}.
#' @param weights, Prior weights of the model. Mandatory when the binomial family is selected. In this case, the name changes to total Number of Trials, and the dependent variable now refers to the proportion of success (between 0 and 1).
#' @param workingResponseVsLinearPredictorPlot, Displays a scatter plot of the model's working responses z against the predicted linear predictor values.
#'    Defaults to \code{FALSE}.
#' @param ... options that are not an argument of this function: the options of an older version of the
#'   analysis, to be used together with `version`. They are upgraded to the options of this version.
#' @export
GeneralizedLinearModel <- function(
          data = NULL,
          version = "1",
          formula = NULL,
          isNuisance = NULL,
          brantTest = FALSE,
          coefficientCi = FALSE,
          coefficientCiLevel = 0.95,
          coefficientEstimate = TRUE,
          contrasts = list(),
          covarianceRatio = FALSE,
          covariates = list(types = list(), value = list()),
          dependent = list(types = list(), value = ""),
          devianceGoodnessOfFit = FALSE,
          devianceResidualQqPlot = FALSE,
          devianceResidualVsFittedPlot = FALSE,
          devianceResidualVsPredictorPlot = FALSE,
          dfbetas = FALSE,
          dffits = FALSE,
          distributionTable = FALSE,
          equationTable = FALSE,
          factors = list(types = list(), value = list()),
          family = "bernoulli",
          formulaExport = FALSE,
          formulaExportFormat = "r",
          formulaExportModel = "classical",
          glmAME = FALSE,
          glmAMECI = 0.95,
          glmAMEFinite = FALSE,
          glmAMEMeasure = "difference",
          glmAMEStep = 1,
          glmAMETarget = "observed",
          glmAMEVar = list(types = "unknown", value = ""),
          glmBandAlpha = 0.16,
          glmCV = FALSE,
          glmCVCoverage = 0.95,
          glmCVFolds = 10,
          glmCVGroup = list(types = "unknown", value = ""),
          glmCVModel = "classical",
          glmCVPredictions = FALSE,
          glmCVRepeats = 1,
          glmCVSeed = 42,
          glmCentilePrefix = "GLM",
          glmCluster = list(types = "unknown", value = ""),
          glmClusters = list(types = list(), value = list()),
          glmColourLabel = "",
          glmCompareCV = FALSE,
          glmCompareModels = FALSE,
          glmCookPlot = FALSE,
          glmCovariance = "model",
          glmCustomPlot = FALSE,
          glmCustomPlotCode = "theme(axis.title = element_text(face = 'bold'))",
          glmDiagnosticsPage = "residual",
          glmAssumptionSummary = FALSE,
          glmAssumptionAlpha = 0.05,
          glmDispersionCheck = FALSE,
          glmDispersionPredictors = list(types = list(), value = list()),
          glmDispersionSimulations = 499,
          glmEffectsScale = "response",
          glmEmmAverageResponse = FALSE,
          glmEmmContrastCI = TRUE,
          glmEmmPairwise = FALSE,
          glmEmmSlopeVar = list(types = "unknown", value = ""),
          glmEmmSlopes = FALSE,
          glmEmmWeights = "equal",
          glmEstimateSize = 2.5,
          glmExplainedDeviance = TRUE,
          glmExportIndividualCI = FALSE,
          glmFlip = FALSE,
          glmIndividualCI = FALSE,
          glmIndividualCILevel = 0.95,
          glmIndividualCIMethod = "delta",
          glmIndividualCISeed = 42,
          glmIndividualCISimulations = 199,
          glmIndividualNorm = FALSE,
          glmLineLabel = "",
          glmLineWidth = 0.9,
          glmLinkEffects = FALSE,
          glmLogX = FALSE,
          glmLogY = FALSE,
          glmManualPalette = "#0072B2;#D55E00;#009E73",
          glmNormCases = FALSE,
          glmNormOffset = 0,
          glmNormScore = 0,
          glmNormStandard = TRUE,
          glmNormTrials = 1,
          glmNormValues = "",
          glmNormWeight = 1,
          glmPalette = "default",
          glmPercentileCI = FALSE,
          glmPercentileCILevel = 0.95,
          glmPercentileCIMethod = "delta",
          glmPercentileCISeed = 42,
          glmPercentileCISimulations = 199,
          glmPercentileLevels = "5;10;25;50;75;90;95",
          glmPercentilePlot = FALSE,
          glmPercentileTrials = 1,
          glmPercentileWeight = 1,
          glmPlotCI = TRUE,
          glmPlotCILevel = 0.95,
          glmPlotFacet = list(types = "unknown", value = ""),
          glmPlotGroup = list(types = "unknown", value = ""),
          glmPlotJitterX = 0.1,
          glmPlotJitterY = 0,
          glmPlotLegend = "right",
          glmPlotLine = list(types = "unknown", value = ""),
          glmPlotMode = "marginal",
          glmPlotObservations = FALSE,
          glmPlotTheme = "jasp",
          glmPlotViolins = FALSE,
          glmPlotX = list(types = "unknown", value = ""),
          glmPlotXLimits = FALSE,
          glmPlotXMax = 1,
          glmPlotXMin = 0,
          glmPlotY = "response",
          glmPlotYLimits = FALSE,
          glmPlotYMax = 1,
          glmPlotYMin = 0,
          glmPointAlpha = 0.35,
          glmPointSize = 1.5,
          glmQQEnvelope = FALSE,
          glmQQEnvelopeB = 199,
          glmQQEnvelopeLevel = 0.95,
          glmQQEnvelopeResidual = "quantile",
          glmQQEnvelopeSeed = 42,
          glmQQEnvelopeType = "pointwise",
          glmResidualOrder = FALSE,
          glmDependenceMaxLag = 10,
          glmSaveCentiles = FALSE,
          glmSaveMid = TRUE,
          glmSaveStandard = FALSE,
          glmStandardMean = 100,
          glmStandardSD = 15,
          glmSaveZ = TRUE,
          glmScaleLocation = FALSE,
          glmThemeAxisAngle = 0,
          glmThemeAxisLines = TRUE,
          glmThemeBackground = "white",
          glmThemeBase = "classic",
          glmThemeBoldLabels = FALSE,
          glmThemeBorder = FALSE,
          glmThemeFont = "sans",
          glmThemeMajorGrid = FALSE,
          glmThemeMinorGrid = FALSE,
          glmThemePanel = "white",
          glmThemeSize = 12,
          glmTitle = "",
          glmUseVariableDispersion = TRUE,
          glmVariableDispersion = FALSE,
          glmViolinAlpha = 0.2,
          glmViolinWidth = 0.9,
          glmXLabel = "",
          glmYLabel = "",
          interceptTerm = TRUE,
          leverage = FALSE,
          link = "logit",
          mahalanobis = FALSE,
          marginalMeansCi = FALSE,
          marginalMeansCiWidth = 0.95,
          marginalMeansComparison = FALSE,
          marginalMeansComparisonWith = 0,
          marginalMeansContrast = FALSE,
          marginalMeansPAdjustment = "holm",
          marginalMeansResponse = TRUE,
          marginalMeansSd = 1,
          marginalMeansVars = list(types = list(), value = list()),
          modelTerms = list(optionKey = "components", types = list(), value = list()),
          offset = list(types = list(), value = ""),
          otherGlmModel = "multinomialLogistic",
          partialResidualPlot = FALSE,
          pearsonGoodnessOfFit = FALSE,
          pearsonResidualQqPlot = FALSE,
          pearsonResidualVsFittedPlot = FALSE,
          pearsonResidualVsPredictorPlot = FALSE,
          percentileTable = FALSE,
          plotHeight = 320,
          plotWidth = 480,
          predictionsSavedToData = FALSE,
          predictionsSavedToDataColumn = "",
          quantileResidualOutlierTable = FALSE,
          quantileResidualOutlierTableTopN = 3,
          quantileResidualQqPlot = FALSE,
          quantileResidualVsFittedPlot = FALSE,
          quantileResidualVsPredictorPlot = FALSE,
          residualCasewiseDiagnostic = FALSE,
          residualCasewiseDiagnosticCooksDistanceThreshold = 1,
          residualCasewiseDiagnosticType = "outliersOutside",
          residualCasewiseDiagnosticZThreshold = 3,
          residualStatistic = FALSE,
          residualsSavedToData = FALSE,
          residualsSavedToDataColumn = "",
          residualsSavedToDataType = "raw",
          seed = 1,
          setSeed = FALSE,
          standardizedResidualOutlierTable = FALSE,
          standardizedResidualOutlierTableTopN = 3,
          studentizedResidualOutlierTable = FALSE,
          studentizedResidualOutlierTableTopN = 3,
          tolerance = FALSE,
          vif = FALSE,
          weights = list(types = list(), value = ""),
          workingResponseVsLinearPredictorPlot = FALSE,
          ...) {

   options <- mget(setdiff(names(formals(sys.function())), "..."), envir = environment(), inherits = FALSE)
   options <- c(options, list(...))
   if (!all(nzchar(names(options))) || anyDuplicated(names(options)))
      stop("The extra options given to GeneralizedLinearModel must be named, each name once.")
   if (...length() > 0L && missing(version))
      stop("GeneralizedLinearModel has no option ", paste(names(list(...)), collapse = ", "), ". Options of an older version need the `version` they were written for.")
   options[["data"]] <- NULL
   options[["version"]] <- NULL


   if (!jaspBase::jaspResultsCalledFromJasp() && !is.null(data)) {
      jaspBase::storeDataSet(data)
   }

   if (!is.null(formula)) {
      if (!inherits(formula, "formula")) {
         formula <- as.formula(formula)
      }
      options$formula <- jaspBase::jaspFormula(formula, data)
   }
   optionsWithFormula <- c("isNuisance", "contrasts", "covariates", "dependent", "factors", "family", "formulaExportFormat", "formulaExportModel", "glmAMEMeasure", "glmAMETarget", "glmAMEVar", "glmCVGroup", "glmCVModel", "glmCluster", "glmClusters", "glmCovariance", "glmCustomPlotCode", "glmDiagnosticsPage", "glmDispersionPredictors", "glmEffectsScale", "glmEmmSlopeVar", "glmEmmWeights", "glmIndividualCIMethod", "glmPalette", "glmPercentileCIMethod", "glmPlotFacet", "glmPlotGroup", "glmPlotLegend", "glmPlotLine", "glmPlotMode", "glmPlotTheme", "glmPlotX", "glmPlotY", "glmQQEnvelopeResidual", "glmQQEnvelopeType", "glmThemeBase", "marginalMeansPAdjustment", "marginalMeansVars", "modelTerms", "offset", "otherGlmModel", "weights")
   for (name in optionsWithFormula) {
      if ((name %in% optionsWithFormula) && inherits(options[[name]], "formula")) options[[name]] = jaspBase::jaspFormula(options[[name]], data)   }

   # Options not given in the call get their default from the form, which can depend on the other options.
   options <- options[names(options) %in% names(match.call())[-1L]]
   return(jaspBase::runWrappedAnalysis("jaspRegressionPlus", "GeneralizedLinearModel", "GeneralizedLinearModel.qml", options, version, TRUE))
}
