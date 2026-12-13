Generalized Linear Models
===
A generalized linear model (GLM) is a flexible extension of ordinary linear regression. A widely used GLM is binary logistic regression. Generally speaking, a GLM consists of a **random component** and a **systematic component**:

- The random component specifies an appropriate probability distribution for the response variable. For example, a binomial distribution is appropriate for proportions of a total.
- The systematic component specifies how the explanatory variables relate to the mean of the response. For example, in binary logistic regression, the logit link function is used to map the responses (i.e. probabilities) to the linear combination of predictors (i.e. *linear predictor*).

### Family and link
The following table summarized the available distributions (also called families) and link functions, as well as the suitable type of response data. The asterisk * indicates the canonical/default link function for a specific family.

| Family           | Links                                               | Response Data       |
|------------------|-----------------------------------------------------|---------------------|
| Bernoulli        | Logit*, Probit, Cauchit, Complementary Log-Log, Log | Binary              |
| Binomial         | Logit*, Probit, Cauchit, Complementary Log-Log, Log | Proportions, Counts |
| Gaussian         | Identity*, Log, Inverse                             | Continuous          |
| Gamma            | Identity, Log, Inverse*                             | Positive continuous |
| Inverse Gaussian | Identity, Log, Inverse, 1/mu^2*                     | Positive continuous |
| Poisson          | Identity, Log*, Square-root                         | Counts              |

### Assumptions
- Lack of outliers: All responses were generated from the same process, so that the same model is appropriate for all the observations.
- Independence: The responses are independent of each other.
- Distribution: The responses come from the specified EDM.
- Link function: The correct link function is used.
- Linearity: All important explanatory variables are included, and each explanatory variable is included in the linear predictor on the correct scale.
- Variance function: The correct variance function is used.
- Dispersion parameter: Constant only when the model assumes constant dispersion.

### Input and Output
#### Variables
- Dependent variable: The response variable.
- Covariates: Quantitative variables, such as age, height and IQ.
- Factors: Qualitative variables, such as gender and group memberships.
- Weights: Prior weights of the model. Mandatory when the binomial family is selected. In this case, the name changes to "Total Number of Trials", and the dependent variable now refers to the proportion of success (between 0 and 1).
- Family: Distribution for the response variable.
- Link: Link function.

#### Model
- Components and model terms
  - Components: All the independent variables and covariates that can be included in the model.
  - Model terms: The terms representing the factors and covariates included in the model. By default, only the main effects are included.
  - Add to null model: Each model term can be added to the null model.
- Include intercept: Selected by default. This adds an intercept term to the model.

#### Statistics
- Default Model Summary Table (always given)
  - Model: The different hypotheses (i.e. null vs. alternative) that are compared.
  - Deviance: The residual deviance of the model, i.e., how much worse the model fits than the saturated model (a model with one parameter per observation). For a binary dependent variable this equals -2*log(likelihood); for the Gaussian family it is the residual sum of squares.
  - Residual df: The residual degrees of freedom of the corresponding model, i.e., the number of observations minus the number of estimated parameters.
  - AIC: Akaike Information Criterion.
  - BIC: Bayesian Information Criterion.
  - X2: The chi-squared statistic of the likelihood ratio test comparing the model (H1) against the null model (H0), i.e., the difference in deviance. Shown for the Bernoulli, Binomial, Poisson, and Other families.
  - F: The F statistic comparing the model (H1) against the null model (H0), i.e., the difference in deviance divided by df and by the estimated dispersion of H1. Shown instead of X2 for the Gaussian, Gamma, and Inverse Gaussian families, because their dispersion is estimated.
  - df: The degrees of freedom of this model comparison, i.e., the difference in the number of estimated parameters between H1 and H0. For the chi-squared test, report these degrees of freedom (not the residual df). For the F-test, report them together with the residual df of H1, i.e., F(df, residual df of H1). Not shown for Firth logistic regression.
  - p: The p-value of the chi-squared test or, for the Gaussian, Gamma, and Inverse Gaussian families, of the F-test.
- Model Fit: A table providing information about the goodness-of-fit of the model, including the corresponding fit statistic, the degree of freedom (df) and the p-value.
  - Deviance goodness-of-fit: Goodness-of-fit test based on deviance residuals, comparing the current model against the saturated model.
  - Pearson goodness-of-fit: Goodness-of-fit test based on Pearson residuals, comparing the current model against the saturated model.  
- Parameter Estimates:
  - Estimates: Ticked by default. This gives a table summarizing the model's parameter estimates, standard error around the parameter estimates, the test statistic (t or z), and the p-value.
  - Confidence intervals: Provide the confidence intervals around the parameter estimates. The level of the confidence intervals can be specified (default is 95%).

#### Diagnostics
- Analysis of Residuals: The following options provide visual diagnostics of the model assumptions based on residuals.
  - Deviance Residuals: Provide different types of diagnostic plots based on deviance residuals.
    - Residuals vs. fitted: A scatter plot of the standardized deviance residuals against the fitted values (with constant-information scale transformations).
    - Residuals vs. predictor: Scatter plots of the standardized deviance residuals against every predictor on its original scale.

  - Pearson Residuals: Provide different types of diagnostic plots based on Pearson residuals.
    - Residuals vs. fitted: A scatter plot of the standardized Pearson residuals against the fitted values (with constant-information scale transformations).
    - Residuals vs. predictor: Scatter plots of the standardized Pearson residuals against every predictor on its original scale.

  - Quantile Residuals: Provide different types of diagnostic plots based on quantile residuals. Highly recommended for discrete families (e.g. Bernoulli, Binomial, Poisson)
    - Residuals vs. fitted: A scatter plot of the standardized quantile residuals against the fitted values (with constant-information scale transformations).
    - Residuals vs. predictor: Scatter plots of the standardized quantile residuals against every predictor on its original scale.
    - Q-Q plot: Q-Q plot of the standardized quantile residuals.
  - Other Plots
    - Partial residual plots: Partial residual plots across predictors.
    - Working responses vs. linear predictor: A scatter plot of the model's working responses z against the predicted linear predictor values.
- Show outliers: A table showing the top n cases, ranked descendingly based on the size of the residuals. Note that the shown cases are not necessarily outliers. The column "Case Number" refers to the row number of the observation in the data set.
  - Top n standardized quantile residuals
  - Top n standardized deviance residuals
  - Top n studentized deviance residuals
- Residuals:
  - Casewise diagnostic: Casewise and summarized diagnostics for the residuals.
    - Standard residual > 3: Outliers outside x standard deviations: Display diagnostics for cases where the absolute value of the standardized residual is larger than x; default is x=3.
    - Cook's distance > 1 : Display diagnostics for cases where the value of Cook’s distance is larger than x; default is x = 1. 
    - All cases: Display diagnostics for all cases.
  - Cases are marked as influential in the table, according to the following thresholds:
    - DFBETAS: When the absolute value of DFBETAS is greater than 1.      
    - DFFITS: When the absolute value of DFFITS is greater than 3 * sqrt(k/(n-k)) where k refers to the number of parameters in the model and n refers to the sample size.
    - Covariance ratio: When the covariance ratio is greater than 3 * k/(n-k).
    - Cook's distance: When Cook's distance exceeds the 50th percentile of the F distribution with (k, n-k) degrees of freedom.
    - Leverages: When the leverages are greater than 3 * k/n.
  - Append residuals to data: Save the residuals of the most complex model as a new column in the data file.
- Multicollinearity: A table showing multicollinearity diagnostics of the model. The choices of measures are as follows.
  - Tolerance
  - VIF: Variance Inflation Factor.

#### Estimated Marginal Means and Contrast Analysis
- Model variables: Variables that can be used for computing estimated marginal means.
- Selected variables: Variables for which the estimated marginal means will be computed.
- Confidence interval: Width/level of the confidence interval for the estimated marginal means.
- Levels of covariates at mean +/- SD: What should be the "levels" of continuous variables (expressed in standard deviations) for which are the estimated marginal means computed. For instance, 1 means that the estimated marginal means for a covariate would be given at three values of the covariate, namely 1 SD below the mean, the mean, and 1 SD above the mean.
- Compare marginal means to: Value to which will be the estimated marginal means compared. The default is 0.
- Use response scale: Decide whether the estimated marginal means should be computed on the response scale or untransformed linear scale. The former is selected by default.
- Specify contrasts: Create a table for specifying contrasts based on the estimated marginal means. The row indices correspond to column "Level" in the estimated marginal means output table. Columns with variable names contain the (combinations of) variables levels for each estimated marginal mean. Columns named "Contrast 1, 2, ..." are used for specifying the contrasts. To set a contrast between two marginal means, enter -1 and 1 to the corresponding rows. Interactions can be tested by specifying differences between the changes in marginal means of one variable across levels of another variable.
- P-value adjustment: Only available when contrasts are specified. To correct for multiple comparison testing and avoid Type I errors, different methods for correcting the p-value are available:
  - Holm
  - Multivariate-t
  - Scheffe
  - Tukey
  - None
  - Bonferroni
  - Hommel

#### Advanced Options
- Set seed: This gives you the possibility of setting a random seed for the plots and tables based on quantile residuals in the Diagnostics Section. Concretely, every time you generate a plot or a table based on quantile residuals, you get a slightly different plot or table because one step in the calculation of the quantile residuals involves drawing random values from a distribution. By setting a random seed of your choice here (the default is 1), you make sure that you can get exactly the same plots and tables based on quantile residuals. 


### Referneces
---
Dunn, P. K., & Smyth, G. K. (2018). *Generalized linear models with examples in R*. New York: Springer.

### R Packages
---
- stats
- statmod
- emmeans
- ggplot2

### Custom standard scores

The normal-equivalent score is obtained from the conditional percentile (the mid-percentile for discrete outcomes). Select a target mean M and a strictly positive target SD S to obtain M + S × z. This same scale is used in the individual and casewise tables, their confidence intervals, saved standard-score columns, and executable formula exports. For example, 50 and 10 give T scores; 100 and 15 give IQ-type scores. These are transformations of model-based scores, not separate normative distributions.

When upgrading a 0.96.5 analysis, a legacy T-only scale maps to 50/10, while a saved standard-score scale takes precedence if both saved scales were selected. If only legacy T was saved, its scale takes precedence. Otherwise 100/15 is retained when both display scales were selected. Existing data columns are not renamed by this upgrade; inspect any old T-score columns before reusing them. The new interface produces one standard-score scale per analysis.

### Conditional assumption diagnostics

The fast summary checks the response support, convergence and rank, and computes plug-in conditional probability integral transforms (PIT), fitted-value mean discrepancies, squared Pearson residuals and observed/expected zero frequencies where relevant. Discrete responses use randomised PIT values with a reproducible seed (the advanced seed when selected, otherwise 42). It also describes the joint variable-dispersion model when one is fitted. The conservative asymptotic Pearson check is reported only for eligible count models. Support and numerical checks are structural; other descriptive indicators do not imply that a distribution is adequate. Residual dependence and separation require additional investigation.

The optional classical GLM parametric bootstrap refits each simulated data set once for all four discrepancy statistics. It uses Cramer-von Mises PIT distance, binned Pearson mean patterns, either the Pearson dispersion ratio or the variation of squared residuals across the fitted design, and the absolute standardised zero-frequency discrepancy. Individual Bernoulli models have no separate dispersion test or informative separate zero-frequency test. P-values are unadjusted exploratory checks and are withheld when inapplicable or fewer than 95% of refits provide finite statistics. Changing alpha does not require refitting the bootstrap. The existing Q-Q envelope is separate and still uses its own refits. The joint variable-dispersion model receives descriptive diagnostics only.

## Regression Plus: practical guidance

### Assumption checks
Choose the response family before interpreting residual plots. Gaussian responses have variance phi; Gamma responses have variance phi times the squared mean; inverse Gaussian responses have variance phi times the cubed mean. Poisson counts have variance equal to their mean; binomial counts with n trials have variance n p(1-p). For a single Bernoulli response the variance is determined by p. A variable dispersion model changes phi where supported. Prior weights change the variance interpretation.

The analytical summary checks the response support, fitting criteria and conditional mean and variance patterns. Structural checks can be satisfied or violated directly. Descriptive discrepancies are exploratory. Calibrated tests report evidence of violation or no violation detected at the chosen significance level; a large p-value does not establish that the model is correct. Independence requires design knowledge and, when appropriate, residual-order or group diagnostics.

Use the quantile residual Q-Q plot to assess distributional fit across families. For discrete responses, the probability integral transform is randomised within the probability mass of each observation. The normal reference is approximate after fitting. A simulated envelope refits classical GLMs and is more computationally demanding; pointwise envelopes do not provide simultaneous coverage. Legacy residual-type options remain available to saved analyses. Pearson and deviance residual-versus-predictor plots remain useful for mean and variance patterns; their distributions need not be normal.

The calibrated assumption checks share parametric bootstrap refits. They currently apply to classical GLMs, not joint variable-dispersion fits. Sparse grouped counts may invalidate asymptotic goodness-of-fit tests. Inspect influence and collinearity separately; an atypical observation is not necessarily influential.

### Normative assessment
The conditional percentile describes the fitted response distribution at specified predictors. Discrete responses use a mid-percentile convention when reporting normative scores. The normal-equivalent score is the standard normal quantile of that probability. A standard score is M + SD times the normal-equivalent score. Choose M = 50 and SD = 10 for T scores, or M = 100 and SD = 15 for IQ-like reporting. These choices do not validate a clinical norm. Confidence intervals quantify estimation uncertainty according to the selected method; they are not individual prediction intervals.

### Estimation and validation
Model-based and robust covariance estimators change uncertainty estimates, not the fitted mean. Cluster-robust inference requires suitable independent clusters. Grouped cross-validation keeps each selected group in one fold; ordinary row-wise validation assumes that rows can be separated without leakage. Use held-out scores to assess generalisation rather than in-sample fit alone. Conditional dispersion and marginal means answer different questions; response-scale averages need not equal inverse-link transformations of averaged linear predictors.

### Interface organisation

Model contains mean-model terms, intercept and the optional dispersion model. The latter is a separate fit for supported continuous families; existing classical GLM coefficient tables remain unchanged. Statistics contains fit measures and coefficient output. Assumption checks groups the analytical summary, calibrated checks, residual plots, influence, unusual observations and collinearity. The diagnostic category selector changes the visible controls, not the selected outputs. Estimation settings includes the random seed. For ordinal logistic regression, the proportional-odds check is shown in this same section instead of the classical GLM diagnostic categories. The quantile residual Q-Q plot is the common distributional diagnostic; an optional simulated envelope gives a different reference, not a second residual definition.

### Residual checks
The normal Q-Q plot is restricted to randomised quantile residuals. Selecting a simulated envelope replaces the plain plot, rather than producing a second Q-Q plot. The envelope simulates and refits the classical GLM; it does not assess the separately fitted variable-dispersion model. The envelope-only switch remains usable for older analyses. Legacy Pearson and deviance Q-Q options are retained in the syntax interface but are not rendered by the GLM. Residuals against predictors remain available for deviance, Pearson and quantile residuals because they support different exploratory views. The default outlier table uses the largest absolute quantile residuals. Legacy deviance outlier table flags remain supported for saved analyses.

Residual dependence combines the existing residual sequence plot with a table and plot of lagged correlations of standardised Pearson residuals. Use this only when included observation order represents a meaningful sequence. Lag is counted in included observations, not calendar time. If observations were omitted, gaps are not represented. The correlations are descriptive and have no naive p-values or independence confidence limits. Conditional independence cannot be established from a near-zero correlation. A GLM does not model clustered residual dependence by itself; use a model appropriate to the design.
