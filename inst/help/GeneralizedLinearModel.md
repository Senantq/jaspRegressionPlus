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

## Regression Plus — extended user guide (English)

### 1. Start with the scientific question

In **Generalized Linear Model**, choose the response, explanatory variables, family and link. Use Gaussian identity for a continuous approximately symmetric response, Gamma with a log link for a strictly positive continuous response when the variance rises with the square of its mean, and Poisson with a log link for counts. Bernoulli models analyse two outcomes; grouped binomial models use a success proportion and the number of trials. These are candidate working models, not rules for automatically selecting a distribution. Inspect the response support and conditional mean and variance before interpreting the results.

The linear predictor is `eta = X beta`, with an offset added when specified. The mean is `mu = g^{-1}(eta)`. Include theoretically justified interactions in **Model**. A coefficient is a change on the link scale at fixed values of the other design columns. Exponentiating a log coefficient gives a ratio of fitted means at the corresponding comparison; a logit coefficient gives a conditional odds ratio. With interactions, the effect of one predictor depends on the other predictors. Use estimated means, contrasts or slopes to express the comparison of interest.

### 2. Inference for repeated or clustered observations

In **Statistics > Inference**, select the coefficient covariance. Model-based covariance uses the fitted variance and independence assumptions. HC0–HC4 are heteroscedasticity-consistent estimators for independent observational units. They do not address correlation within groups.

For repeated observations or a crossed design, select **Cluster-robust (one or more dimensions)** and place the identifiers in the dedicated **Cluster identifiers (1 to 4)** box. You do not need to include these identifiers among the fixed predictors. For example, enter `participant` and `stimulus` as two cluster dimensions and enter `task`, `emotion` and their interaction in the mean model. The same identifiers must refer to the same units across rows. For nested classes labelled 1, 2, etc. in multiple schools, create a unique school–class identifier before analysis. Clustering only on the intersection of participant and stimulus is not a two-way correction.

The implementation uses `sandwich::vcovCL(type = "HC1", cadjust = TRUE, fix = FALSE, multi0 = FALSE)`. For two dimensions, it adds the cluster covariance contributions for A and B and subtracts the contribution of the A–B intersections. It uses all complete fitted observations and aligns identifiers to their model-frame rows. HC1 and the cluster-count correction reduce certain finite-sample biases. Wald z tests and chi-square tests use asymptotic reference distributions; there is no small-sample degrees-of-freedom correction. Up to four dimensions are supported to limit the exponential growth in intersection calculations.

Inspect the cluster counts and the joint Wald tests of coefficient blocks. These tests assess the null hypothesis that all design-column coefficients belonging to a term are zero, conditional on the other columns. Their meaning depends on contrast coding and interactions. They are not sequential likelihood-ratio tests. Singular blocks cannot be tested. The analysis warns if any dimension has fewer than 30 clusters: this is a heuristic, not a guarantee of valid inference above 30. A few dominant clusters can also make asymptotic inference unreliable. An indefinite covariance or non-positive variance prevents robust inference rather than triggering an undocumented eigenvalue adjustment.

Cluster-robust coefficient estimates, standard errors, Wald intervals, estimated marginal means, contrasts, slopes and average marginal effects use the same coefficient covariance where those outputs are available. The working fitted means and likelihood remain unchanged by the covariance calculation. Missing cluster identifiers can change the set of observations used in the fit. In the new cluster mode, independence-based nested-model and count goodness-of-fit p-values are withheld. Other distributional diagnostics, conditional normative intervals and likelihood criteria remain model-based. Robust covariance does not establish a correct response distribution, remove omitted-variable bias, or turn a GLM into a GLMM. Use the independent cluster selector for new analyses; the legacy single-cluster option remains available for saved analyses.

### 3. Diagnostics and model adequacy

Use the analytical assumption overview first. Check convergence, response support, rank, collinearity and residual patterns. A quantile residual is the standard normal quantile of the conditional probability integral transform (PIT). Discrete outcomes use a randomised PIT within the observed probability mass. The Q–Q plot assesses distributional patterns against an approximate normal reference. A simulated envelope is a different reference for the same residual definition; classical parametric bootstrap refits are considerably more expensive than analytical checks.

Plot residuals against fitted values and included predictors to look for systematic mean errors and changing dispersion. Examine the influence table separately from unusual observations. VIF and GVIF describe collinearity in the fixed-effect design; cut-offs are descriptive conventions. Where an observation sequence is scientifically meaningful, the residual-dependence panel reports lagged correlations. A lag counts included observations, not time units. A near-zero correlation does not establish independence. Calibrated tests and simulation envelopes assuming independent rows are not calibrated for clustered data simply because the coefficient covariance is robust.

### 4. Normative assessment and dispersion

For an observed score `y` and profile `x`, the fitted conditional distribution provides a percentile. With a continuous response, this is `F(y | x)`. For discrete responses, the mid-percentile is `F(y- | x) + 0.5 P(Y = y | x)`. The normal-equivalent score is `Phi^{-1}(p)` and the selected standard score is `M + SD * z`. For example, M = 50 and SD = 10 gives a T-score metric; M = 100 and SD = 15 gives an IQ-like metric. Neither transformation validates a clinical norm by itself.

For supported continuous families, **Model > Dispersion model** fits a separate variable-dispersion model. Select predictors only when the scientific question or diagnostic patterns justify varying dispersion. Select explicitly whether to use that fit in normative outputs. The ordinary GLM coefficient table still describes the classical mean model. An interval around a fitted percentile expresses estimation uncertainty under the chosen method. It is not a prediction interval for a future individual. Robust coefficient covariance does not validate the fitted conditional distribution.

Use the formula export to record the fitted equation, predictor coding, link and dispersion assumptions. Preserve the same units and factor levels when applying it to new observations. Extrapolation beyond the normative sample requires caution.

### 5. Marginal effects, prediction and validation

Estimated marginal means evaluate a reference grid; average marginal effects standardise over selected profiles. With nonlinear links, applying the inverse link to an average linear predictor generally differs from averaging the response-scale predictions. State the target scale, averaging weights, contrast and multiplicity correction when reporting results. Confidence intervals for means quantify parameter uncertainty, not individual variation.

Use **Predictive validation** to assess held-out predictions. A row-wise split can leak information when the same participant or stimulus occurs in training and validation. Select a meaningful grouping variable for grouped validation. Holding out participants tests generalisation to unseen participants, whereas holding out stimuli tests generalisation to unseen stimuli; neither alone guarantees generalisation to both. The existing grouped-validation interface uses one grouping dimension at a time. Report the fold strategy, seed and predictive metric. AIC/BIC compare working likelihoods and do not become cluster-adjusted criteria.

### 6. Reporting example

“A Gamma GLM with a log link modelled the positive outcome as a function of task, emotion and their interaction. We estimated HC1 sandwich covariance with two-way clustering by participant and stimulus and used asymptotic Wald inference. We report the number of observations and clusters in each dimension, estimates and 95% confidence intervals, and the coding of the fixed effects.” Add the reason for choosing this working mean model, exclusions and limitations. Do not describe the fitted GLM as a mixed-effects model.

### References for cluster-robust inference

- Cameron, A. C., Gelbach, J. B., & Miller, D. L. (2011). Robust inference with multiway clustering. *Journal of Business & Economic Statistics*, 29(2), 238–249. https://doi.org/10.1198/jbes.2010.07136
- Zeileis, A., Köll, S., & Graham, N. (2020). Various versatile variances: An object-oriented implementation of clustered covariances in R. *Journal of Statistical Software*, 95(1). https://doi.org/10.18637/jss.v095.i01
- R package sandwich: https://sandwich.r-forge.r-project.org/reference/vcovCL.html


---

## Regression Plus — guide utilisateur en français

Ce guide couvre les fonctionnalités étendues de l'analyse **Modèle linéaire généralisé**. Les intitulés anglais entre guillemets correspondent aux contrôles de l'interface actuelle.

### 1. Définir le modèle de moyenne

Choisissez la variable dépendante, les variables explicatives, la famille de distribution et la fonction de lien. Le modèle gaussien avec lien identité convient à certaines réponses quantitatives continues. Une loi Gamma avec lien logarithmique constitue une option pour une réponse strictement positive dont la variance croît avec le carré de la moyenne. La loi de Poisson permet de modéliser des comptages. La loi de Bernoulli concerne deux issues ; la loi binomiale agrégée utilise une proportion de succès et un nombre d'essais. Ces choix restent des hypothèses de travail à examiner au regard des données et du plan expérimental.

Le prédicteur linéaire s'écrit `eta = X beta`, auquel s'ajoute éventuellement un offset. La moyenne conditionnelle vaut `mu = g^{-1}(eta)`. Dans **Model**, spécifiez les effets principaux et les interactions justifiées. Un coefficient exprime une variation sur l'échelle du lien, à valeurs constantes des autres colonnes de la matrice de plan. Son exponentielle donne un rapport de moyennes ajustées avec un lien log ou un rapport de cotes avec un lien logit, pour la comparaison correspondante. En présence d'interactions, interprétez les effets conditionnels à l'aide des moyennes estimées, des contrastes ou des pentes.

### 2. Inférence robuste pour données groupées

Dans **Statistics > Inference**, sélectionnez la covariance des coefficients. La covariance conventionnelle dépend des hypothèses du modèle, notamment de l'indépendance des observations. Les estimateurs HC0 à HC4 corrigent certaines formes d'hétéroscédasticité lorsque les unités d'observation restent indépendantes. Ils ne corrigent pas, à eux seuls, la dépendance intra-groupe.

Pour des mesures répétées ou des facteurs de groupement croisés, choisissez **Cluster-robust (one or more dimensions)**. Glissez les identifiants dans **Cluster identifiers (1 to 4)**. Par exemple, sélectionnez `participant` et `stimulus` comme facteurs de groupement, puis spécifiez `tâche`, `émotion` et leur interaction dans le modèle de moyenne. Les identifiants de cluster restent distincts des prédicteurs. Une classe numérotée 1 dans deux écoles différentes doit recevoir deux identifiants uniques. Un identifiant combinant participant et stimulus ne remplace pas une correction à deux dimensions.

Le module utilise `sandwich::vcovCL(type = "HC1", cadjust = TRUE, fix = FALSE, multi0 = FALSE)`. Avec deux dimensions A et B, il additionne les contributions de A et B, puis soustrait celle des intersections A–B. Il aligne les identifiants sur les observations complètes effectivement utilisées pour ajuster le GLM. HC1 et la correction du nombre de clusters visent à réduire certains biais en échantillon fini. Les tests de Wald z et du khi-deux reposent sur des approximations asymptotiques ; ils n'appliquent pas de correction spécifique des degrés de liberté pour les petits échantillons. Le module limite le nombre de dimensions à quatre, car le nombre d'intersections augmente exponentiellement.

Consultez le tableau des effectifs de clusters. Le module signale les dimensions comportant moins de 30 clusters. Ce seuil est une convention d'alerte et ne garantit pas la validité des tests au-delà de 30. Des groupes très déséquilibrés ou dominants peuvent également compromettre l'inférence. Une covariance indéfinie ou des variances non positives interrompent l'inférence robuste ; aucune correction spectrale silencieuse n'est appliquée.

Les tests de Wald conjoints testent la nullité des coefficients des colonnes associées à chaque terme, conditionnellement aux autres colonnes du modèle. Leur interprétation dépend du codage des facteurs et des interactions. Les blocs de covariance singuliers ne font pas l'objet d'un test. Il ne s'agit pas de tests séquentiels du rapport de vraisemblance.

La covariance robuste intervient dans les erreurs standards, les intervalles de Wald, les moyennes marginales estimées, les contrastes, les pentes et les effets marginaux moyens lorsque ces sorties sont disponibles. Elle ne modifie pas les moyennes ajustées ni la vraisemblance du GLM. La présence d'identifiants manquants peut toutefois modifier les observations retenues. Dans ce nouveau mode, les p-values des tests emboîtés et des tests d'ajustement de comptages fondés sur l'indépendance sont masquées. Les autres diagnostics distributionnels, les intervalles normatifs et les critères de vraisemblance demeurent fondés sur le modèle. Utilisez le sélecteur indépendant des clusters pour les nouvelles analyses ; l'ancien mode à un seul facteur reste disponible pour la compatibilité des analyses sauvegardées.

Un GLM à covariance robuste constitue une alternative à certains modèles mixtes difficiles à ajuster. Il vise la moyenne spécifiée sans effets aléatoires. Il ne corrige ni un biais de spécification de la moyenne, ni l'omission d'une variable importante. Avec un lien non linéaire, ses coefficients peuvent différer des coefficients conditionnels d'un GLMM. Il ne permet pas d'estimer les variances ni les pentes aléatoires individuelles.

### 3. Vérifier les conditions d'application

Commencez par le résumé analytique des diagnostics. Vérifiez la convergence, le support de la réponse, le rang du modèle, la colinéarité et les motifs résiduels. Le résidu quantile correspond au quantile de la loi normale centrée réduite associé à la transformation intégrale de probabilité conditionnelle (PIT). Pour les réponses discrètes, le PIT est randomisé dans la masse de probabilité de la valeur observée. Le graphique Q-Q compare ces résidus à une référence normale approximative après ajustement. Une enveloppe simulée apporte une référence supplémentaire pour la même définition des résidus. Le bootstrap paramétrique classique demande de réajuster des modèles et peut donc être coûteux.

Examinez les résidus en fonction des valeurs ajustées et des prédicteurs pour rechercher des écarts systématiques de moyenne et de dispersion. Une observation atypique n'est pas nécessairement influente. Les VIF/GVIF décrivent la colinéarité ; leurs seuils restent des conventions. Lorsque l'ordre des observations a un sens scientifique, les corrélations résiduelles retardées permettent une exploration de la dépendance séquentielle. Le retard compte des positions parmi les observations retenues, non des unités de temps. Une corrélation proche de zéro ne démontre pas l'indépendance. La covariance robuste des coefficients ne rend pas les enveloppes et tests simulés sous indépendance valides pour des données groupées.

### 4. Étalonnage et dispersion

Pour un score observé `y` et un profil `x`, la distribution conditionnelle estimée fournit un centile. Pour une réponse continue, il s'agit de `F(y | x)`. Pour une réponse discrète, le mi-centile vaut `F(y- | x) + 0,5 P(Y = y | x)`. Le score normal équivalent est `Phi^{-1}(p)`. On obtient ensuite le score standard `M + SD * z`. Par exemple, M = 50 et SD = 10 correspond à une échelle T ; M = 100 et SD = 15 à une échelle analogue à celle du QI. Ces transformations ne valident pas à elles seules des normes cliniques.

Pour les familles continues prises en charge, la section **Model > Dispersion model** permet d'estimer séparément une dispersion dépendante de prédicteurs. Sélectionnez les prédicteurs justifiés par les données et le modèle théorique. Indiquez si les résultats normatifs doivent utiliser cet ajustement. Le tableau ordinaire des coefficients continue de décrire le GLM classique. Un intervalle autour d'un centile ajusté quantifie l'incertitude d'estimation selon la méthode retenue ; il ne s'agit pas d'un intervalle de prédiction individuel. La covariance robuste des coefficients ne valide pas la distribution normative.

L'export des formules permet de documenter l'équation, le lien, le codage des prédicteurs et la dispersion estimée. Conservez les mêmes unités et niveaux lors de l'application à de nouvelles observations. Une extrapolation au-delà de la population de référence exige de la prudence.

### 5. Effets marginaux et validation prédictive

Les moyennes marginales estimées reposent sur une grille de référence. Les effets marginaux moyens standardisent les effets sur des profils sélectionnés. Avec un lien non linéaire, la transformation inverse d'une moyenne du prédicteur linéaire diffère généralement de la moyenne des prédictions sur l'échelle de réponse. Précisez l'échelle, les pondérations, les contrastes et la correction des comparaisons multiples. Un intervalle de confiance autour d'une moyenne ne représente pas la variabilité individuelle.

Utilisez **Predictive validation** pour évaluer la prédiction hors échantillon. Une séparation aléatoire des lignes risque d'introduire une fuite d'information quand un participant ou un stimulus apparaît dans l'entraînement et la validation. La validation groupée permet de retenir des groupes entiers. Retenir des participants teste la généralisation à de nouveaux participants ; retenir des stimuli teste la généralisation à de nouveaux stimuli. Aucun de ces choix ne garantit à lui seul une généralisation simultanée aux deux. L'interface actuelle de validation groupée prend en charge une dimension à la fois. Rapportez les plis, la graine et les métriques prédictives. L'AIC et le BIC comparent des vraisemblances de travail ; ils ne deviennent pas des critères robustes au groupement.

### 6. Exemple de rédaction

« Nous avons ajusté un GLM Gamma avec un lien logarithmique pour modéliser la réponse en fonction de la tâche, de l'émotion et de leur interaction. Nous avons estimé une covariance sandwich HC1 avec deux dimensions de groupement (participant et stimulus). Nous avons utilisé des tests de Wald asymptotiques et rapporté les estimations, les intervalles de confiance à 95 %, les effectifs de clusters et le codage des facteurs. » Justifiez le modèle de moyenne et les exclusions. Décrivez le modèle comme un GLM, pas comme un GLMM.

### Références sur la covariance robuste

- Cameron, A. C., Gelbach, J. B., & Miller, D. L. (2011). Robust inference with multiway clustering. *Journal of Business & Economic Statistics*, 29(2), 238–249. https://doi.org/10.1198/jbes.2010.07136
- Zeileis, A., Köll, S., & Graham, N. (2020). Various versatile variances: An object-oriented implementation of clustered covariances in R. *Journal of Statistical Software*, 95(1). https://doi.org/10.18637/jss.v095.i01
- Documentation de sandwich : https://sandwich.r-forge.r-project.org/reference/vcovCL.html
