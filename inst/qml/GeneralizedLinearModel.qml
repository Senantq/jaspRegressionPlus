// Plus UI help revision 09
//
// Copyright (C) 2013-2018 University of Amsterdam
//
// This program is free software: you can redistribute it and/or modify
// it under the terms of the GNU Affero General Public License as
// published by the Free Software Foundation, either version 3 of the
// License, or (at your option) any later version.
//
// This program is distributed in the hope that it will be useful,
// but WITHOUT ANY WARRANTY; without even the implied warranty of
// MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
// GNU Affero General Public License for more details.
//
// You should have received a copy of the GNU Affero General Public
// License along with this program.  If not, see
// <http://www.gnu.org/licenses/>.
//

// Modified by Quentin Sénant, 2026: fitted equations and executable percentile formulas.

import QtQuick
import QtQuick.Layouts
import JASP
import JASP.Controls
import "./common"		as Common

// All Analysis forms must be built with the From QML item
Form
{
	info: qsTr("A generalized linear model (GLM) is a flexible extension of ordinary linear regression. A widely used GLM is binary logistic regression. Generally speaking, a GLM consists of a random component and a systematic component:\n") +
    " The random component specifies an appropriate probability distribution for the response variable. For example, a binomial distribution is appropriate for proportions of a total.\n" +
    " The systematic component specifies how the explanatory variables relate to the mean of the response. For example, in binary logistic regression, the logit link function is used to map the responses (i.e. probabilities) to the linear combination of predictors (i.e. linear predictor).\n" +
	"## " + qsTr("Family and link") + "\n" + "The following table summarizes the available distributions, also called families, and link functions, as well as the suitable type of response data. The asterisk * indicates the canonical/default link function for a specific family.\n" + "\n" +
	"- Bernoulli\n" + "\t" + "- Links: Logit*, Probit, Cauchit, Complementary log-log, log.\n" + "\t" + "- Response type: Proportions, counts.\n" +
	"- Binomial\n" + "\t" + "- Links: Logit*, Probit, Cauchit, Complementary Log-Log, Log.\n" + "\t" + "- Response type: Proportions, counts.\n" +
	"- Gaussian\n" + "\t" + "- Links: Identity*, Log, Inverse.\n" + "\t" + "- Response type: Continuous.\n" +
	"- Gamma\n" + "\t" + "- Links: Identity, Log, Inverse*.\n" + "\t" + "- Response type: Positive continuous.\n" +
	"- Inverse Gaussian\n" + "\t" + "- Links: Identity, Log, Inverse, 1/mu^2*.\n" + "\t" + "- Response type: Positive continuous.\n" +
	"- Poisson\n" + "\t" + "- Identity, Log*, Square-root.\n" + "\t" + "- Response type: Counts.\n" +
	"## " + qsTr("Assumptions") + "\n" + "- Lack of outliers: All responses were generated from the same process, so that the same model is appropriate for all the observations.\n" +
    "- Independence: The responses are independent of each other.\n" + "- Distribution: The responses come from the specified EDM.\n" + "- Link function: The correct link function is used.\n" +
	"- Linearity: All important explanatory variables are included, and each explanatory variable is included in the linear predictor on the correct scale.\n" + "- Variance function: The correct variance function is used.\n" +
	"- Dispersion parameter: The dispersion parameter is constant only when a constant-dispersion model is specified.\n" + "## " + qsTr("Input")

	id: form
	property int analysis:	Common.Type.Analysis.GLM
	property int framework:	Common.Type.Framework.Classical

	Formula
	{
		lhs: "dependent"
		rhs: [{ name: "modelTerms", extraOptions: "isNuisance" }]
		userMustSpecify: "covariates"
	}

	Common.GlmInputComponent {id: input}

	Section
	{
		title: qsTr("Model")

		VariablesForm
		{
			preferredHeight: jaspTheme.smallDefaultVariablesFormHeight

			AvailableVariablesList
			{
				name: 	"availableTerms"
				title: 	qsTr("Components")
				info: qsTr("All the independent variables and covariates that can be included in the model.")
				source: ['covariates', 'factors']
				width: 	parent.width / 4
			}
			ModelTermsList { width: parent.width * 5 / 9 }
		}

		CheckBox
		{
			name:		"interceptTerm"
			label:		qsTr("Include intercept")
			info: qsTr("Selected by default. This adds an intercept term to the model.")
			checked:	true
		}

    Group {
        title: qsTr("Dispersion model")
        enabled: input.otherFamilyNotSelected
        CheckBox {
            name: "glmVariableDispersion"; label: qsTr("Model dispersion (continuous families)")
            info: qsTr("Separate maximum-likelihood fit for Gaussian, Gamma and inverse Gaussian models. Select dispersion predictors. Existing GLM tables remain unchanged.")
            VariablesForm {
                preferredHeight: jaspTheme.smallDefaultVariablesFormHeight
                AvailableVariablesList { name: "glmDispersionAvailable"; title: qsTr("Predictors"); source: ["covariates", "factors"] }
                AssignedVariablesList { name: "glmDispersionPredictors"; title: qsTr("Dispersion predictors") }
            }
            CheckBox { name: "glmUseVariableDispersion"; label: qsTr("Use this model for normative assessment and percentile curves"); checked: true }
        }
    }
}
	Section
	{
		title: qsTr("Estimation settings")
		SetSeed {}
		info: qsTr("Set seeds: This gives you the possibility of setting a random seed for the bootstrap dispersion diagnostics and the plots and tables based on quantile residuals in the Diagnostics Section. Concretely, every time you generate a plot or a table based on quantile residuals, you get a slightly different plot or table because one step in the calculation of the quantile residuals involves drawing random values from a distribution. By setting a random seed of your choice here (the default is 1), you make sure that you can get exactly the same plots and tables based on quantile residuals.")
		enabled: input.otherFamilyNotSelected
	}


	Section
	{
		title: qsTr("Statistics")

		Group
		{
			title: qsTr("Model Fit"); info: qsTr("A table providing information about the goodness-of-fit of the model, including the corresponding fit statistic, the degree of freedom (df) and the p-value.")
			CheckBox { name: "devianceGoodnessOfFit";	label: qsTr("Deviance goodness of fit"); info: qsTr("Reports the residual deviance. The chi-square p-value is available only when the count-model approximation is appropriate.")}
			CheckBox { name: "pearsonGoodnessOfFit";	label: qsTr("Pearson goodness of fit"); info: qsTr("Reports the sum of squared Pearson residuals. The chi-square p-value is available only when the count-model approximation is appropriate.")	}
			CheckBox { name: "glmExplainedDeviance"; label: qsTr("Explained deviance"); checked: true; enabled: input.otherFamilyNotSelected
                info: qsTr("Relative reduction in deviance from the displayed reference model to the full model.") }
            CheckBox {
                name: "glmCompareModels"; label: qsTr("Compare models (maximum likelihood)"); enabled: input.otherFamilyNotSelected
                CheckBox { name: "glmCompareCV"; label: qsTr("Include cross-validated predictive log likelihood"); info: qsTr("Uses the fold, repetition and seed settings in Predictive Validation.") }
            }
		}

        Group {
            title: qsTr("Inference")
            enabled: input.otherFamilyNotSelected
            DropDown {
                id: glmCovariance
                name: "glmCovariance"; label: qsTr("Coefficient covariance"); startValue: "model"
                values: [ { label: qsTr("Model-based"), value: "model" },
                          { label: "HC0", value: "HC0" }, { label: "HC1", value: "HC1" },
                          { label: "HC2", value: "HC2" }, { label: "HC3", value: "HC3" },
                          { label: "HC4", value: "HC4" },
                          { label: qsTr("Cluster-robust (one-way)"), value: "cluster" },
                          { label: qsTr("Cluster-robust (one or more dimensions)"), value: "multiCluster" } ]
                info: qsTr("Robust covariance affects coefficient and effect inference, not the fitted distribution or likelihood tests.")
            }
            DropDown {
                name: "glmCluster"; label: qsTr("Cluster variable")
                source: "factors"; addEmptyValue: true
                visible: glmCovariance.currentValue === "cluster"
            }
            VariablesForm {
                visible: glmCovariance.currentValue === "multiCluster"
                enabled: visible
                preferredHeight: jaspTheme.smallDefaultVariablesFormHeight
                AvailableVariablesList { name: "glmClusterAvailable"; title: qsTr("Available variables") }
                AssignedVariablesList {
                    name: "glmClusters"; title: qsTr("Cluster identifiers (1 to 4)")
                    allowedColumns: ["nominal", "ordinal"]
                    allowTypeChange: true
                    info: qsTr("Select crossed or nested grouping identifiers. They are not added as predictors. Use unique identifiers for nested units; few clusters may make asymptotic inference unreliable.")
                }
            }
        }

		Group
		{
			title: qsTr("Coefficients")
			CheckBox
			{
				name:		"coefficientEstimate"
				label:		qsTr("Estimates")
				info: qsTr("Selected by default. This gives a table summarizing the model's parameter estimates, standard error around the parameter estimates, the test statistic (t or z), and the p-value.")
				checked:	true
			}
			CheckBox {
				name:				"coefficientCi"
				label:				qsTr("Confidence intervals")
				info: qsTr("Provide the confidence intervals around the parameter estimates. The level of the confidence intervals can be specified (default is 95%).")
				childrenOnSameRow:	true
				CIField { name: "coefficientCiLevel" }
			}
			CheckBox {
				name: "glmLinkEffects"; label: qsTr("Link-specific effect sizes"); checked: false
				enabled: input.otherFamilyNotSelected
				info: qsTr("Exponentiate coefficients for log, logit and complementary log-log links. For other links use response-scale differences or slopes.")
			}
		}
		Group
		{
			title: qsTr("Model equations")
			enabled: input.otherFamilyNotSelected

			CheckBox
			{
				name: "equationTable"
				label: qsTr("Systematic component")
				checked: false
				info: qsTr("Display the fitted model in vector notation on the link and response scales.")
			}

			CheckBox
			{
				name: "distributionTable"
				label: qsTr("Random component")
				checked: false
				info: qsTr("Display the conditional distribution and its estimated variance.")
			}

			CheckBox
			{
				name: "percentileTable"
				label: qsTr("Conditional percentiles")
				checked: false
				info: qsTr("Display the conditional cumulative distribution function and percentile formulas.")
			}

			CheckBox
			{
				name: "formulaExport"
				label: qsTr("Exportable formulas")
				checked: false
				info: qsTr("Display executable formulas with fitted coefficients and dispersion for new observations.")
                DropDown {
                    name: "formulaExportModel"; label: qsTr("Model"); startValue: "classical"
                    values: [ { label: qsTr("Classical GLM"), value: "classical" },
                              { label: qsTr("Variable dispersion"), value: "variable" } ]
                }
                CheckBox {
                    name: "glmExportIndividualCI"; label: qsTr("Export individual percentile CI formulas")
                    info: qsTr("Compact model-based delta formulas using the confidence level in Normative Assessment.")
                }
				DropDown
				{
					name: "formulaExportFormat"
					label: qsTr("Format")
					startValue: "r"
					values: [
						{ label: "R", value: "r" },
						{ label: qsTr("LibreOffice Calc (decimal point)"), value: "calc" },
						{ label: qsTr("LibreOffice Calc (decimal comma)"), value: "calcComma" },
						{ label: qsTr("Excel (English)"), value: "excel" },
						{ label: qsTr("Excel (French)"), value: "excelFr" }
					]
				}
			}
		}

	}

	Section
	{
		title: qsTr("Assumption checks")
		enabled: input.otherFamilyNotSelected || input.isOrdinalModel
		columns: 1

        DropDown {
            id: diagnosticsPage
            visible: input.otherFamilyNotSelected
            enabled: input.otherFamilyNotSelected
            name: "glmDiagnosticsPage"; label: qsTr("Diagnostic category")
            startValue: "residual"
            values: [ { label: qsTr("Residual plots"), value: "residual" },
                      { label: qsTr("Summary and calibrated checks"), value: "assumptions" },
                      { label: qsTr("Influence diagnostics"), value: "influence" },
                      { label: qsTr("Show outliers"), value: "outliers" },
                      { label: qsTr("Multicollinearity"), value: "collinearity" } ]
            info: qsTr("Switch between option groups. Selected diagnostics remain active.")
        }

		Group
		{
			visible: input.otherFamilyNotSelected && diagnosticsPage.currentValue === "influence"
			title: qsTr("Influence diagnostics")
			columns: 1
			Common.OutlierComponent { id: outlierComponent }
			CheckBox { info: qsTr("Cook distance measures the change in fitted coefficients or predictions induced by deleting an observation; a large value warrants investigation, not automatic exclusion."); name: "glmCookPlot"; label: qsTr("Cook's distance plot") }
		}

		Group
		{
			visible: input.otherFamilyNotSelected && diagnosticsPage.currentValue === "residual"
			title: qsTr("Residual plots")
			columns: 1
			Group
{
	title: qsTr("Analysis of Residuals"); info: qsTr("The following options provide visual diagnostics of the model assumptions based on residuals.")
	Layout.rowSpan: 3
	Group
	{
		title: qsTr("Deviance Residuals"); info: qsTr("Provides different types of diagnostic plots based on deviance residuals.")
		CheckBox { name: "devianceResidualVsFittedPlot";	label: qsTr("Residuals vs. fitted"); info: qsTr("Displays a scatter plot of the standardized deviance residuals against the fitted values (with constant-information scale transformations).")	}
		CheckBox { name: "devianceResidualVsPredictorPlot";	label: qsTr("Residuals vs. predictor"); info: qsTr("Displays a scatter plot of the standardized deviance residuals against every predictor on its original scale.")	}
		CheckBox { name: "devianceResidualQqPlot"; visible: false;	label: qsTr("Q-Q plot")		; info: qsTr("Displays a Q-Q plot of the standardized deviance residuals.")		}
	}

	Group
	{
		title: qsTr("Pearson Residuals"); info: qsTr("Provides different types of diagnostic plots based on Pearson residuals.")
		CheckBox { name: "pearsonResidualVsFittedPlot";	label: qsTr("Residuals vs. fitted"); info: qsTr("Displays a scatter plot of the standardized Pearson residuals against the fitted values (with constant-information scale transformations).") 	}
		CheckBox { name: "pearsonResidualVsPredictorPlot";	label: qsTr("Residuals vs. predictor"); info: qsTr("Displays a scatter plot of the standardized Pearson residuals against every predictor on its original scale.")	}
		CheckBox { name: "pearsonResidualQqPlot"; visible: false;	label: qsTr("Q-Q plot"); info: qsTr("Displays a Q-Q plot of the standardized Pearson residuals.")			}

	}

	Group
	{
		title: qsTr("Quantile Residuals"); info: qsTr("Provides different types of diagnostic plots based on quantile residuals. Highly recommended for discrete families (e.g., Bernoulli, Binomial, Poisson).")
		CheckBox { name: "quantileResidualVsFittedPlot";	label: qsTr("Residuals vs. fitted"); info: qsTr("Displays a scatter plot of the standardized quantile residuals against the fitted values (with constant-information scale transformations).")		}
		CheckBox { name: "quantileResidualVsPredictorPlot";	label: qsTr("Residuals vs. predictor"); info: qsTr("Displays a scatter plot of the standardized quantile residuals against every predictor on its original scale.")	}
		CheckBox { name: "quantileResidualQqPlot";	label: qsTr("Quantile residual Q-Q plot"); info: qsTr("Compares randomised quantile residuals with a normal reference. Systematic departures may indicate conditional distribution or mean misspecification. Fitted parameters affect the reference.")					}
            CheckBox {
                name: "glmQQEnvelope"; label: qsTr("Add simulated envelope to Q-Q plot")
                info: qsTr("Simulate from the classical GLM and refit each simulated data set. The default uses randomised quantile residuals. Refitting accounts for parameter estimation under the fitted classical model. Legacy analyses may retain their original residual type.")
                CIField { name: "glmQQEnvelopeLevel" }
                DropDown { visible: false; name: "glmQQEnvelopeResidual"; label: qsTr("Residuals"); startValue: "quantile"
                    values: [{label: qsTr("Randomised quantile"), value: "quantile"}, {label: qsTr("Scaled Pearson"), value: "pearson"}, {label: qsTr("Scaled deviance"), value: "deviance"}] }
                DropDown { name: "glmQQEnvelopeType"; label: qsTr("Envelope"); startValue: "pointwise"
                    values: [{label: qsTr("Pointwise"), value: "pointwise"}, {label: qsTr("Simultaneous (approximate)"), value: "global"}] }
                IntegerField { name: "glmQQEnvelopeB"; label: qsTr("Simulations"); min: 99; max: 1999; defaultValue: 199 }
                IntegerField { name: "glmQQEnvelopeSeed"; label: qsTr("Seed"); min: 1; defaultValue: 42 }
            }
	}

	Group
	{
		title: qsTr("Other Plots")
		CheckBox { name: "partialResidualPlot";	label: qsTr("Partial residual plots"); info: qsTr("Displays partial residual plots across predictors.")					}
		CheckBox { name: "workingResponseVsLinearPredictorPlot";	label: qsTr("Working responses vs. linear predictor"); info: qsTr("Displays a scatter plot of the model's working responses z against the predicted linear predictor values.")	}
	}
}

			CheckBox { info: qsTr("Examine the spread of standardised residuals across fitted values. The response variance need not be constant in a GLM."); name: "glmScaleLocation"; label: qsTr("Scale-location plot") }
			CheckBox { info: qsTr("Look for systematic changes across observation order. This plot is useful only when the row order has a meaningful interpretation."); name: "glmResidualOrder"; label: qsTr("Residual dependence (included observation order)")
                IntegerField { name: "glmDependenceMaxLag"; label: qsTr("Maximum lag"); defaultValue: 10; min: 1; max: 100 }
            }
		}

		Group
		{
			columns: 1
			visible: input.otherFamilyNotSelected && diagnosticsPage.currentValue === "assumptions"
			title: qsTr("Summary and calibrated checks")
            CheckBox {
                name: "glmAssumptionSummary"
                label: qsTr("Conditional assumption summary (fast)")
                info: qsTr("Check the response support, fitting criteria, conditional distribution, mean and variance. Descriptive indicators do not establish that an assumption is satisfied. Also reports the fitted variable dispersion model when available.")
            }
            DoubleField { info: qsTr("Threshold for calibrated p-values. A non-significant result means no violation was detected, not that the assumption is proven."); name: "glmAssumptionAlpha"; label: qsTr("Diagnostic significance level"); defaultValue: 0.05; min: 0.001; max: 0.5; decimals: 3; fieldWidth: 75 }
			CheckBox
			{
				name: "glmDispersionCheck"
				label: qsTr("Calibrated assumption checks (parametric bootstrap)")
				info: qsTr("One classical GLM refit per simulated data set supplies conditional distribution, mean, dispersion and zero-frequency checks. Individual Bernoulli models omit redundant dispersion and zero-frequency tests. No joint dispersion or mixed model refits here.")
				IntegerField { name: "glmDispersionSimulations"; label: qsTr("Simulations"); defaultValue: 499; min: 99; max: 9999; fieldWidth: 75 }
			}
		}

		Group
		{
			columns: 1
			visible: input.otherFamilyNotSelected && diagnosticsPage.currentValue === "outliers"
			title: qsTr("Show Outliers"); info: qsTr("A table showing the top n cases, ranked descendingly based on the size of the residuals. Note that the shown cases are not necessarily outliers. The column Case Number refers to the row number of the observation in the data set.")
			CheckBox
			{
				name:				"quantileResidualOutlierTable"
				label: qsTr("Largest absolute quantile residuals")
				info: qsTr("Top n standardized quantile residuals.")
				childrenOnSameRow:	true
				IntegerField { name: "quantileResidualOutlierTableTopN"; defaultValue: 3	}
			}
			CheckBox
			{ visible: false;
				name:				"standardizedResidualOutlierTable"
				label:				qsTr("Standardized deviance residuals: top")
				info: qsTr("Top n standardized deviance residuals.")
				childrenOnSameRow:	true
				IntegerField { name: "standardizedResidualOutlierTableTopN"; defaultValue: 3		}
			}
			CheckBox
			{ visible: false;
				name:				"studentizedResidualOutlierTable"
				label:				qsTr("Studentized deviance residuals: top")
				info: qsTr("Top n studentized deviance residuals.")
				childrenOnSameRow:	true
				IntegerField { name: "studentizedResidualOutlierTableTopN"; defaultValue: 3		}
			}
		}



		Group
		{
			columns: 1
			visible: input.otherFamilyNotSelected && diagnosticsPage.currentValue === "collinearity"
			title: qsTr("Multicollinearity"); info: qsTr(" A table showing multicollinearity diagnostics of the model. The choices of measures are as follows.")
			CheckBox { name: "tolerance";	label: qsTr("Tolerance"); info: qsTr("Indicates how much of a predictor’s variance is not explained by other predictors.")	}
			CheckBox { name: "vif";			label: qsTr("VIF")	; info: qsTr("Variance inflation factor, which indicates how much variance of a predictor is inflated by multicollinearity among the predictor variables.")		}
		}

		Group
		{
			title:   qsTr("Proportional odds")
			visible: input.isOrdinalModel

			CheckBox
			{
				name:  "brantTest"
				label: qsTr("Brant test of proportional odds")
			}
		}
}

	Section
	{
		title: qsTr("Plots")
		enabled: input.otherFamilyNotSelected

		Group
		{
			title: qsTr("Model plot")
			DropDown {
				id: glmPlotX
				name: "glmPlotX"; label: qsTr("Horizontal axis")
				source: ["covariates", "factors"]
				addEmptyValue: true
			}
			DropDown {
				id: glmPlotY
				name: "glmPlotY"; label: qsTr("Vertical axis")
				startValue: "response"
				values: [ { label: qsTr("Estimated mean (response scale)"), value: "response" },
				          { label: qsTr("Linear predictor (link scale)"), value: "link" } ]
			}
			DropDown {
				name: "glmPlotGroup"; label: qsTr("Colour factor")
				source: "factors"; addEmptyValue: true
			}
			DropDown {
				name: "glmPlotLine"; label: qsTr("Line type factor")
				source: "factors"; addEmptyValue: true
			}
			DropDown {
				name: "glmPlotFacet"; label: qsTr("Separate panels")
				source: "factors"; addEmptyValue: true
			}
			DropDown {
				name: "glmPlotMode"; label: qsTr("Other predictors")
				startValue: "marginal"
				values: [ { label: qsTr("Average factors on link scale"), value: "marginal" },
				          { label: qsTr("Average factors on response scale"), value: "marginalResponse" },
				          { label: qsTr("Hold at reference levels and means"), value: "conditional" } ]
				info: qsTr("Unselected covariates are held at their means. Response-scale averaging applies only when the vertical axis is on the response scale.")
			}
			CheckBox {
				name: "glmPlotObservations"; label: qsTr("Show observations"); checked: false
				enabled: glmPlotY.currentValue === "response"
				DoubleField { name: "glmPlotJitterX"; label: qsTr("Horizontal jitter"); defaultValue: 0.1; min: 0; fieldWidth: 75; info: qsTr("In predictor units, or in units of subgroup spacing for categorical predictors.") }
				DoubleField { name: "glmPlotJitterY"; label: qsTr("Vertical jitter"); defaultValue: 0; min: 0; fieldWidth: 75; info: qsTr("In response units.") }
			}
			CheckBox {
				name: "glmPlotViolins"; label: qsTr("Show violins"); checked: false
				enabled: glmPlotY.currentValue === "response"
				info: qsTr("Observed score densities for a categorical horizontal axis, excluding Bernoulli responses. These are descriptive, not model-based distributions.")
			}
			CheckBox {
				name: "glmPlotCI"; label: qsTr("Confidence intervals for the estimated mean"); checked: true
				childrenOnSameRow: true
				CIField { name: "glmPlotCILevel" }
			}
		}

        Group {
            title: qsTr("Conditional percentile curves")
            CheckBox {
                name: "glmPercentilePlot"; label: qsTr("Show percentile curves")
                info: qsTr("Use the axes, groups and panels of the model plot. Unselected factors are fixed at reference levels; covariates at means.")
                TextField { name: "glmPercentileLevels"; label: qsTr("Percentiles (%)"); defaultValue: "5;10;25;50;75;90;95"; fieldWidth: 180 }
                CheckBox {
                    name: "glmPercentileCI"; label: qsTr("Pointwise confidence intervals")
                    info: qsTr("Uncertainty of estimated quantiles, assuming independent observations and the fitted distribution. Not prediction intervals.")
                    CIField { name: "glmPercentileCILevel" }
                    DropDown { name: "glmPercentileCIMethod"; label: qsTr("Method"); startValue: "delta"
                        values: [{label: qsTr("Parametric delta (continuous; bootstrap for discrete)"), value: "delta"}, {label: qsTr("Parametric bootstrap"), value: "bootstrap"}] }
                    IntegerField { name: "glmPercentileCISimulations"; label: qsTr("Simulations"); min: 99; max: 1999; defaultValue: 199; fieldWidth: 75 }
                    IntegerField { name: "glmPercentileCISeed"; label: qsTr("Seed"); min: 1; defaultValue: 42; fieldWidth: 75 }
                }
                IntegerField { name: "glmPercentileTrials"; label: qsTr("Binomial trials"); min: 1; defaultValue: 1; fieldWidth: 70 }
                DoubleField { name: "glmPercentileWeight"; label: qsTr("Precision weight (continuous)"); min: 0.000001; defaultValue: 1; fieldWidth: 75 }
            }
        }

		Group
		{
			title: qsTr("Appearance")

            DropDown {
                id: glmPlotTheme
                name: "glmPlotTheme"; label: qsTr("Plot theme"); startValue: "jasp"
                info: qsTr("Applies to the fitted model and conditional percentile plots. Diagnostic plots retain the JASP theme. Void hides axes and axis labels.")
                values: [ { label: qsTr("JASP (default)"), value: "jasp" },
                          { label: qsTr("Grey"), value: "grey" },
                          { label: qsTr("Black and white"), value: "bw" },
                          { label: qsTr("Classic"), value: "classic" },
                          { label: qsTr("Minimal"), value: "minimal" },
                          { label: qsTr("Light"), value: "light" },
                          { label: qsTr("Dark"), value: "dark" },
                          { label: qsTr("Line drawing"), value: "linedraw" },
                          { label: qsTr("Void"), value: "void" },
                          { label: qsTr("Publication"), value: "publication" },
                          { label: qsTr("Presentation"), value: "presentation" },
                          { label: qsTr("Custom"), value: "custom" } ]
            }
            Group {
                title: qsTr("Custom theme")
                columns: 1
                visible: glmPlotTheme.currentValue === "custom"
                DropDown {
                    name: "glmThemeBase"; label: qsTr("Base theme"); startValue: "classic"
                    values: [ { label: qsTr("Classic"), value: "classic" },
                              { label: qsTr("Minimal"), value: "minimal" },
                              { label: qsTr("Black and white"), value: "bw" },
                              { label: qsTr("Light"), value: "light" } ]
                }
                TextField { name: "glmThemeFont"; label: qsTr("Font family"); defaultValue: "sans"; fieldWidth: 140; info: qsTr("Use sans, serif, mono or an installed font name. Font availability varies by platform.") }
                IntegerField { name: "glmThemeSize"; label: qsTr("Base font size (pt)"); min: 6; max: 36; defaultValue: 12; fieldWidth: 70 }
                TextField { name: "glmThemePanel"; label: qsTr("Panel background"); defaultValue: "white"; fieldWidth: 100; info: qsTr("R colour name or hexadecimal colour. Use a light background for dark plot elements.") }
                TextField { name: "glmThemeBackground"; label: qsTr("Plot background"); defaultValue: "white"; fieldWidth: 100; info: qsTr("R colour name or hexadecimal colour, or transparent.") }
                CheckBox { name: "glmThemeMajorGrid"; label: qsTr("Major grid lines"); checked: false }
                CheckBox { name: "glmThemeMinorGrid"; label: qsTr("Minor grid lines"); checked: false }
                CheckBox { name: "glmThemeBorder"; label: qsTr("Panel border"); checked: false }
                CheckBox { name: "glmThemeAxisLines"; label: qsTr("Axis lines"); checked: true }
                IntegerField { name: "glmThemeAxisAngle"; label: qsTr("X-axis label angle (degrees)"); min: 0; max: 90; defaultValue: 0; fieldWidth: 70 }
                CheckBox { name: "glmThemeBoldLabels"; label: qsTr("Bold axis, legend and panel titles"); checked: false }
            }
            DropDown {
                id: glmPalette; name: "glmPalette"; label: qsTr("Colour palette"); startValue: "default"
                values: [ { label: qsTr("Default"), value: "default" }, { label: "Okabe–Ito", value: "okabe" },
                          { label: "Viridis", value: "viridis" }, { label: "Cividis", value: "cividis" },
                          { label: "ColorBrewer Dark2", value: "dark2" }, { label: "ColorBrewer Set2", value: "set2" },
                          { label: qsTr("Custom"), value: "custom" } ]
            }
            TextField { name: "glmManualPalette"; label: qsTr("Colours (semicolon-separated)"); defaultValue: "#0072B2;#D55E00;#009E73"; fieldWidth: 220; visible: glmPalette.currentValue === "custom" }
            Group {
                title: qsTr("Geometries")
                DoubleField { name: "glmPointSize"; label: qsTr("Observation size"); min: 0.1; max: 10; defaultValue: 1.5 }
                DoubleField { name: "glmPointAlpha"; label: qsTr("Observation opacity"); min: 0; max: 1; defaultValue: 0.35 }
                DoubleField { name: "glmLineWidth"; label: qsTr("Line width"); min: 0.1; max: 5; defaultValue: 0.9 }
                DoubleField { name: "glmEstimateSize"; label: qsTr("Estimate point size"); min: 0.1; max: 10; defaultValue: 2.5 }
                DoubleField { name: "glmBandAlpha"; label: qsTr("Confidence band opacity"); min: 0; max: 1; defaultValue: 0.16 }
                DoubleField { name: "glmViolinWidth"; label: qsTr("Relative violin width"); min: 0.1; max: 1; defaultValue: 0.9 }
                DoubleField { name: "glmViolinAlpha"; label: qsTr("Violin opacity"); min: 0; max: 1; defaultValue: 0.2 }
            }
            Group {
                title: qsTr("Labels and scales")
                TextField { name: "glmTitle"; label: qsTr("Title"); fieldWidth: 180 }
                TextField { name: "glmXLabel"; label: qsTr("Horizontal axis label"); fieldWidth: 180 }
                TextField { name: "glmYLabel"; label: qsTr("Vertical axis label"); fieldWidth: 180 }
                TextField { name: "glmColourLabel"; label: qsTr("Colour legend title"); fieldWidth: 180 }
                TextField { name: "glmLineLabel"; label: qsTr("Line legend title"); fieldWidth: 180 }
                CheckBox { name: "glmLogX"; label: qsTr("Logarithmic horizontal scale") }
                CheckBox { name: "glmLogY"; label: qsTr("Logarithmic vertical scale") }
                CheckBox { name: "glmFlip"; label: qsTr("Flip coordinates") }
            }
            CheckBox {
                name: "glmCustomPlot"; label: qsTr("Custom ggplot2 expressions")
                info: qsTr("Add styling expressions to the existing plot. Only supported ggplot2 styling calls and literal arguments are accepted; general R scripts are not executed. Ctrl+Enter applies the code.")
                TextArea {
                    name: "glmCustomPlotCode"
                    title: qsTr("R plot styling")
                    text: "theme(axis.title = element_text(face = 'bold'))"
                }
            }
			DropDown {
				name: "glmPlotLegend"; label: qsTr("Legend position"); startValue: "right"
				values: [ { label: qsTr("Right"), value: "right" }, { label: qsTr("Left"), value: "left" },
				          { label: qsTr("Top"), value: "top" }, { label: qsTr("Bottom"), value: "bottom" },
				          { label: qsTr("None"), value: "none" } ]
			}
		}

		Group
		{
			title: qsTr("Axis limits")
			CheckBox {
				name: "glmPlotXLimits"; label: qsTr("Custom horizontal range (continuous predictors)"); checked: false
				DoubleField { name: "glmPlotXMin"; label: qsTr("Minimum"); negativeValues: true; defaultValue: 0; fieldWidth: 75 }
				DoubleField { name: "glmPlotXMax"; label: qsTr("Maximum"); negativeValues: true; defaultValue: 1; fieldWidth: 75 }
			}
			CheckBox {
				name: "glmPlotYLimits"; label: qsTr("Custom vertical limits"); checked: false
				DoubleField { name: "glmPlotYMin"; label: qsTr("Minimum"); negativeValues: true; defaultValue: 0; fieldWidth: 75 }
				DoubleField { name: "glmPlotYMax"; label: qsTr("Maximum"); negativeValues: true; defaultValue: 1; fieldWidth: 75 }
			}
		}
	}

	Common.EmmComponent { enabled: input.otherFamilyNotSelected }

	Section
	{
		title: qsTr("Marginal and conditional effects")
		enabled: input.otherFamilyNotSelected
		info: qsTr("Select variables in Estimated Marginal Means and Contrast Analysis first. These settings extend those results. The factor weights also apply to marginal model plots.")
		DropDown {
			name: "glmEmmWeights"; label: qsTr("Factor weights"); startValue: "equal"
			values: [ { label: qsTr("Equal"), value: "equal" }, { label: qsTr("Proportional"), value: "proportional" } ]
		}
		CheckBox {
			name: "glmEmmAverageResponse"; label: qsTr("Average predictions on the response scale"); checked: false
			info: qsTr("Applies when response-scale estimated marginal means are selected. Otherwise, average on the link scale and then apply the inverse link.")
		}
		DropDown {
			name: "glmEffectsScale"; label: qsTr("Scale for contrasts and slopes"); startValue: "response"
			values: [ { label: qsTr("Response scale"), value: "response" }, { label: qsTr("Link scale"), value: "link" } ]
			info: qsTr("Independent of the estimated marginal means display. Response-scale effects average predictions on the response scale over the reference grid.")
		}
		CheckBox {
			name: "glmEmmPairwise"; label: qsTr("Pairwise comparisons of the first selected variable"); checked: false
			info: qsTr("Compare levels separately for each combination of the other selected variables. Contrasts are differences on the selected scale.")
		}
		CheckBox { name: "glmEmmContrastCI"; label: qsTr("Confidence intervals for contrasts"); checked: true }
		CheckBox {
			name: "glmEmmSlopes"; label: qsTr("Conditional slopes"); checked: false
			DropDown {
				name: "glmEmmSlopeVar"; label: qsTr("Continuous predictor")
				source: "covariates"; addEmptyValue: true
			}
			info: qsTr("Estimate slopes at the selected reference-grid values on the selected effects scale.")
		}
        Group {
            title: qsTr("Additional marginal and conditional effects")
            CheckBox {
                name: "glmAME"; label: qsTr("Effects on the response scale")
                DropDown {
                    name: "glmAMETarget"; label: qsTr("Reference population"); startValue: "observed"
                    values: [ { label: qsTr("Observed profiles (AME)"), value: "observed" },
                              { label: qsTr("Reference levels and means"), value: "reference" },
                              { label: qsTr("Individual profile from Normative Assessment"), value: "individual" } ]
                }
                DropDown { name: "glmAMEVar"; label: qsTr("Predictor"); source: ["covariates", "factors"]; addEmptyValue: true }
                DropDown {
                    id: glmAMEMeasure
                    name: "glmAMEMeasure"; label: qsTr("Effect"); startValue: "difference"
                    values: [ { label: qsTr("Difference / slope"), value: "difference" },
                              { label: qsTr("Ratio of average predictions"), value: "ratio" },
                              { label: qsTr("Relative change (%)"), value: "percent" } ]
                }
                CheckBox { name: "glmAMEFinite"; label: qsTr("Finite change for continuous predictor"); checked: false }
                DoubleField { name: "glmAMEStep"; label: qsTr("Change in predictor units"); defaultValue: 1; min: 0.000001; fieldWidth: 75 }
                CIField { name: "glmAMECI"; label: qsTr("Confidence interval") }
            }
        }

	}

    Section {
        title: qsTr("Normative assessment")
        enabled: input.otherFamilyNotSelected
        CheckBox {
            name: "glmIndividualNorm"; label: qsTr("Individual assessment")
            info: qsTr("Enter predictor values in the order shown in the input table, separated by semicolons. Use exact factor labels and decimal points.")
            TextField { name: "glmNormValues"; label: qsTr("Predictor values"); fieldWidth: 220 }
            DoubleField { name: "glmNormScore"; label: qsTr("Observed score (success count for binomial)"); negativeValues: true; defaultValue: 0; fieldWidth: 80 }
            IntegerField { name: "glmNormTrials"; label: qsTr("Binomial trials"); min: 1; defaultValue: 1; fieldWidth: 75 }
            DoubleField { name: "glmNormWeight"; label: qsTr("Precision weight (continuous)"); min: 0.000001; defaultValue: 1; fieldWidth: 75 }
            DoubleField { name: "glmNormOffset"; label: qsTr("Offset (link scale)"); negativeValues: true; defaultValue: 0; fieldWidth: 75 }
            CheckBox { name: "glmIndividualCI"; label: qsTr("Confidence intervals for individual percentiles") }
        }
        Group {
            title: qsTr("Individual confidence interval settings")
            info: qsTr("The confidence level is shared with the formula export. Exports always use the parametric delta method.")
            DropDown { name: "glmIndividualCIMethod"; label: qsTr("Method"); startValue: "delta"
                values: [{label: qsTr("Parametric delta"), value: "delta"}, {label: qsTr("Parametric bootstrap"), value: "bootstrap"}] }
            CIField { name: "glmIndividualCILevel" }
            IntegerField { name: "glmIndividualCISimulations"; label: qsTr("Simulations"); min: 99; max: 1999; defaultValue: 199 }
            IntegerField { name: "glmIndividualCISeed"; label: qsTr("Seed"); min: 1; defaultValue: 42 }
        }
        Group {
            title: qsTr("Standard score scale")
            info: qsTr("Transform the normal-equivalent z score as target mean + target SD × z. The scale also applies to saved columns and executable formulas. Examples: 50/10 for T scores, 100/15 for IQ-type scores, 10/3 for scaled scores.")
            CheckBox { name: "glmNormStandard"; label: qsTr("Display and export standard scores"); checked: true }
            DoubleField { info: qsTr("Target location M of the transformed normal-equivalent score S = M + SD * z. This changes the reporting scale, not the fitted model."); name: "glmStandardMean"; label: qsTr("Target mean"); negativeValues: true; defaultValue: 100; fieldWidth: 90; decimals: 4 }
            DoubleField { info: qsTr("Strictly positive target standard deviation. Use 10 with mean 50 for T scores or 15 with mean 100 for IQ-like scores."); name: "glmStandardSD"; label: qsTr("Target standard deviation"); min: 0.0001; defaultValue: 15; fieldWidth: 90; decimals: 4 }
        }
        CheckBox { name: "glmNormCases"; label: qsTr("Conditional scores for fitted cases"); info: qsTr("Copyable table of in-sample centiles and normal-equivalent scores.") }
        CheckBox {
            name: "glmSaveCentiles"; label: qsTr("Save conditional percentiles to data")
            info: qsTr("Save in-sample scores from the model selected for normative assessment. Excluded observations remain missing.")
            TextField { name: "glmCentilePrefix"; label: qsTr("Column prefix"); defaultValue: "GLM"; fieldWidth: 140 }
            CheckBox { name: "glmSaveMid"; label: qsTr("Mid-percentiles (discrete families)"); checked: true }
            CheckBox { name: "glmSaveZ"; label: qsTr("Normal-equivalent z scores"); checked: true }
            CheckBox { name: "glmSaveStandard"; label: qsTr("Standard scores") }
        }
    }

    Section {
        title: qsTr("Predictive validation")
        enabled: input.otherFamilyNotSelected
        CheckBox {
            name: "glmCV"; label: qsTr("Repeated K-fold cross-validation")
            DropDown {
                name: "glmCVModel"; label: qsTr("Model to validate"); startValue: "classical"
                values: [ { label: qsTr("Classical GLM"), value: "classical" },
                          { label: qsTr("Constant dispersion (maximum likelihood)"), value: "constantML" },
                          { label: qsTr("Variable dispersion"), value: "variable" } ]
            }
            IntegerField { name: "glmCVFolds"; label: qsTr("Folds"); min: 2; max: 20; defaultValue: 10 }
            IntegerField { name: "glmCVRepeats"; label: qsTr("Repetitions"); min: 1; max: 20; defaultValue: 1 }
            IntegerField { name: "glmCVSeed"; label: qsTr("Seed"); min: 1; defaultValue: 42; fieldWidth: 75 }
            DropDown { name: "glmCVGroup"; label: qsTr("Keep groups in the same fold"); source: "factors"; addEmptyValue: true }
            CIField { name: "glmCVCoverage"; label: qsTr("Predictive interval coverage") }
            CheckBox { name: "glmCVPredictions"; label: qsTr("Show out-of-fold predictions") }
        }
    }





	Common.ExportFreq
	{
		enabled: input.otherFamilyNotSelected
		id: exportComponent
	}
}
