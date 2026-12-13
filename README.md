# Regression Plus for JASP

<!-- PLUS:BEGIN:BADGES -->
[![DOI](https://zenodo.org/badge/github/1494461492.svg)](https://doi.org/10.5281/zenodo.25166029)
[![GitHub release](https://img.shields.io/github/v/release/Senantq/jaspRegressionPlus)](https://github.com/Senantq/jaspRegressionPlus/releases/latest)
[![Licence](https://img.shields.io/badge/licence-GPL--2.0--or--later-blue.svg)](https://github.com/Senantq/jaspRegressionPlus)
[![R](https://img.shields.io/badge/language-R-276DC3.svg)](https://www.r-project.org/)
[![JASP](https://img.shields.io/badge/software-JASP-orange.svg)](https://jasp-stats.org/)
<!-- PLUS:END:BADGES -->

## Responsible AI for sustainable research

This project uses AI-assisted software development to create free,
open-source and reusable statistical tools. Its aim is to reduce
researchers' daily reliance on AI systems for repetitive statistical
analyses, while promoting transparency, reproducibility and
methodological autonomy.

<img src="inst/icons/analysis-classical-regression.svg" width="149" height="173" align="right"/>

## Overview

**Regression Plus** is an independent extension of the original [JASP Regression module](https://github.com/jasp-stats/jaspRegression).

It extends the generalised linear model (GLM) analysis to provide additional tools for statistical inference, model interpretation, graphical exploration, predictive validation and regression-based normative assessment.

The project aims to make advanced statistical methods accessible through a graphical user interface, with particular emphasis on psychology, psychometrics and neuropsychology. It also aims to bridge the gap between statistical modelling and its practical applications by providing explicit mathematical equations and exportable formulas for R, Microsoft Excel and LibreOffice Calc.

A further ambition is to address the increasingly routine and sometimes irresponsible use of large language models (LLMs) in research. Regression Plus aims to provide a sufficiently comprehensive, transparent and reproducible statistical workflow to reduce unnecessary reliance on LLM-generated analysis code. By making established statistical methods accessible through a single interface, the project encourages researchers to focus on methodological choices, assumptions and interpretation. It promotes critical and responsible use of AI rather than replacing statistical expertise with automation.

Regression Plus retains the regression analyses inherited from the original module. The additional features focus on the six classical GLM families: Gaussian, Gamma, inverse Gaussian, Poisson, binomial and Bernoulli.

## Features

The following features describe the current experimental implementation. Statistical and interface validation is ongoing.

### Mathematical representation

- Explicit equations for the systematic and random components of GLMs.
- Conditional means, variance functions, distribution parameters and conditional percentiles.
- Coefficients and predictor coding for reproducing fitted models.

[Read the mathematical representation guide](docs/mathematical-representation.md).

### Statistical inference

- Model-based, heteroscedasticity-consistent (HC0–HC4) and one-way cluster-robust coefficient covariance estimators.
- Explained deviance and, for eligible Gaussian identity-link models, automatic reporting of R² and adjusted R².
- Link-specific effect measures, such as odds ratios and ratios of conditional means where appropriate.

[Read the statistical inference guide](docs/statistical-inference.md).

### Model diagnostics

- Residual plots, scale-location plots, residuals in observation order and influence diagnostics.
- Family-specific dispersion checks using parametric simulation.
- Q-Q plots with pointwise or approximate simultaneous simulated envelopes for classical GLMs.
- Outlier and multicollinearity diagnostics inherited from the original module.

[Read the model diagnostics guide](docs/model-diagnostics.md).

### Marginal and conditional effects

- Estimated marginal means, pairwise contrasts and conditional slopes on the link or response scale.
- Effects at reference profiles, effects at user-specified profiles and average effects across observed profiles.
- Absolute differences, ratios of standardised predictions, relative changes and finite changes in continuous predictors.

[Read the marginal and conditional effects guide](docs/marginal-and-conditional-effects.md).

### Data visualisation

- Model predictions and conditional percentile curves with pointwise confidence intervals.
- Independent factor mappings for colour, line type and facets.
- Observed data, adjustable jitter and violin plots for suitable categorical predictors and responses.
- Standard ggplot2 themes, custom themes, palettes, typography, labels and graphical settings.
- An editor for supported ggplot2 styling expressions. The editor restricts the expressions it accepts and does not provide a general-purpose R console.

[Read the data visualisation guide](docs/data-visualisation.md).

### Normative assessment

- Conditional percentiles for individual observed scores, given a specified predictor profile.
- Mid-percentiles for discrete distributions and normal-equivalent z scores.
- T scores (mean 50, standard deviation 10) and standard scores (mean 100, standard deviation 15) on the normal-equivalent scale.
- Model-based delta-method or parametric bootstrap confidence intervals for individual percentiles.
- Tables of in-sample normative scores and options to save selected scores as columns in the JASP data set.

[Read the normative assessment guide](docs/normative-assessment.md).

[Read the guide to normative confidence intervals](docs/normative-confidence-intervals.md).

### Distributional modelling

- Optional modelling of dispersion as a function of predictors for Gaussian, Gamma and inverse Gaussian responses.
- Joint maximum-likelihood estimation of the mean and dispersion components.
- Conditional distributions and normative scores based on the selected constant- or variable-dispersion model.

[Read the distributional modelling guide](docs/distributional-modelling.md).

### Model comparison and predictive validation

- Comparison of compatible models using likelihood-based statistics, AIC and BIC.
- Repeated K-fold cross-validation for classical GLMs and supported variable-dispersion models.
- Optional grouped folds to keep observations from the same group together.
- Predictive performance measures, interval coverage, probability integral transform (PIT) diagnostics and out-of-fold predictions.

[Read the model comparison and predictive validation guide](docs/predictive-validation.md).

### Exportable formulas

- Executable model and normative formulas for R, Microsoft Excel (English and French) and LibreOffice Calc (decimal point or decimal comma).
- Export of conditional means, percentiles and standardised scores.
- Compact delta-method confidence interval formulas based on the fitted conditional distribution and model-based parameter covariance.
- Support for constant and variable dispersion where applicable.

[Read the exportable formulas guide](docs/exportable-formulas.md).

## Installation

Regression Plus is designed for distribution as a community module through the [JASP Online Module Library](https://module-library.jasp-stats.org/).

Once the module is listed, open a compatible standard installation of JASP, open the Online Module Library, search for **Regression Plus**, and install and enable the module. Regression Plus is intended to coexist with the original Regression module and to be installed and updated independently of the core modules.

The intended end-user installation requires neither a separate R installation nor developer mode, a compiler or a development environment. The community build must supply the required package dependencies. Publication and clean-installation testing are pending; the currently working developer installation does not yet demonstrate community distribution compatibility.

## Documentation

The following guides describe the current experimental implementation. They are subject to review and numerical validation.

- [Mathematical representation](docs/mathematical-representation.md)
- [Statistical inference](docs/statistical-inference.md)
- [Model diagnostics](docs/model-diagnostics.md)
- [Marginal and conditional effects](docs/marginal-and-conditional-effects.md)
- [Data visualisation](docs/data-visualisation.md)
- [Normative assessment](docs/normative-assessment.md)
- [Confidence intervals for normative quantities](docs/normative-confidence-intervals.md)
- [Distributional modelling](docs/distributional-modelling.md)
- [Model comparison and predictive validation](docs/predictive-validation.md)
- [Exportable formulas](docs/exportable-formulas.md)
- [Validation and reproducibility checklist](docs/validation.md)
- [Package compatibility and R wrappers](docs/package-compatibility.md)

## Examples

The [Gaussian normative assessment example](examples/normative-demo.R) generates a synthetic data set and calculates conditional scores and model-based delta confidence intervals independently in base R. Run it from the repository root using `Rscript examples/normative-demo.R`. It writes `normative-demo.csv` in the working directory. Import the CSV into JASP, fit a Gaussian identity-link GLM with `completion_time` as the response, `age` as a covariate and `education` as a factor, and compare the profile age 72, education Higher, observed score 43, with the R output. Use unit precision weight and no offset. The example is illustrative and has not yet been validated against the module. It does not provide clinical norms.

## R packages

<img src="https://www.r-project.org/logo/Rlogo.svg" width="100" height="78" align="right"/>

The original Regression module relies on several R packages, including:

- **BAS** — Bayesian variable selection and model averaging for linear models ([CRAN](https://cran.r-project.org/package=BAS)).
- **bstats** — Bayesian statistics utilities ([GitHub](https://github.com/AlexanderLyNL/bstats)).
- **emmeans** — Estimated marginal means and contrasts ([CRAN](https://cran.r-project.org/package=emmeans)).
- **logistf** — Firth's bias-reduced logistic regression ([CRAN](https://cran.r-project.org/package=logistf)).
- **ppcor** — Partial and semi-partial correlation ([CRAN](https://cran.r-project.org/package=ppcor)).
- **VGAM** — Vector generalised linear and additive models ([CRAN](https://cran.r-project.org/package=VGAM)).

The extended graphical features also use **ggplot2** ([CRAN](https://cran.r-project.org/package=ggplot2)). The full package dependency list is maintained in `DESCRIPTION`. The [package dependency and wrapper review](docs/package-compatibility.md) describes the release checks for contributors. `sandwich` is an optional validation reference rather than a runtime requirement.

## Development status

Regression Plus is under active development. Its additional features are currently undergoing statistical and numerical validation.

### Seasonal maintenance and environmental responsibility

The project uses LLM-assisted development. To limit the environmental footprint associated with this use of LLMs, active development and maintenance are restricted to winter (in the Northern Hemisphere). Users can report issues throughout the year, but fixes, updates and responses may be deferred until the next winter maintenance period.

This policy aims to limit the frequency and overall volume of LLM use in development. Its environmental benefit has not been quantified; the footprint of LLM computation also depends on the infrastructure and its energy supply.

Priorities include automated numerical tests, integration tests in JASP, verification of spreadsheet formulas, documentation and reproducibility. The normative tools are experimental and have not been established as validated clinical assessment tools. Regression Plus is independent of the official JASP release.

## Credits

Regression Plus is developed by [Quentin Sénant](https://github.com/Senantq) and builds upon the original JASP Regression module.

The original module is developed by the JASP team. The upstream README credits [Johnny van Doorn](https://github.com/JohnnyDoorn/) (frequentist analyses) and [Don van den Bergh](https://github.com/vandenman/) (Bayesian analyses) as maintainers.

The project acknowledges the original authors and contributors of JASP, the Regression module and its R dependencies.

## Citation

A formal citation is in preparation. In the meantime, please refer to the [Regression Plus repository](https://github.com/Senantq/jaspRegressionPlus), identify the version or Git commit used in your analysis, and acknowledge JASP and the relevant statistical packages.

## Licence

Regression Plus retains the copyright and licence notices of the original source files. The modified R source carries a GNU GPL version 2 or later notice, and the modified QML source carries a GNU AGPL version 3 or later notice. The repository-level licensing documentation will be reviewed against the original module and package metadata before wider distribution.

<!-- PLUS:BEGIN:CITATION -->
## Citing this software

When reporting analyses performed with this software,
please cite the specific version used to ensure reproducibility.

Current archived release:

> Sénant, Q. (2026). *Regression Plus for JASP*
> (Version 0.96.6) [Computer software].
> Zenodo. https://doi.org/10.5281/zenodo.25166030

- Version DOI: [10.5281/zenodo.25166030](https://doi.org/10.5281/zenodo.25166030)
- Concept DOI: [10.5281/zenodo.25166029](https://doi.org/10.5281/zenodo.25166029)

The concept DOI identifies the software across all releases.
The version DOI identifies a specific archived release.
<!-- PLUS:END:CITATION -->

<!-- PLUS:BEGIN:VALIDATION -->
## Development and scientific validation

This software extends the original open-source JASP modules
through AI-assisted development.

The additional statistical methods require ongoing verification,
independent numerical validation and community review.

Researchers should interpret results in accordance with
the assumptions and limitations of each statistical method.

The original JASP developers and contributors retain credit
for their respective contributions.
<!-- PLUS:END:VALIDATION -->

<!-- PLUS:BEGIN:CONTRIBUTIONS -->
## Contributions and bug reports

Contributions, methodological discussions, independent
validations and bug reports are welcome.

Please use the [GitHub issue tracker](https://github.com/Senantq/jaspRegressionPlus/issues)
to report problems or suggest improvements.
<!-- PLUS:END:CONTRIBUTIONS -->


<!-- PLUS:BEGIN:DOCUMENTATION -->
## Documentation

- [Installation guide](INSTALLATION.md)
- [Changelog](CHANGELOG.md)
- [Contributing and independent validation](CONTRIBUTING.md)
- [Statistical documentation](inst/help/)
- [Downloads and releases](https://github.com/Senantq/jaspRegressionPlus/releases)

### Main additional features

- Explicit statistical model equations
- Generalised linear model diagnostics
- Regression-based normative assessment
- Custom standard scores and percentiles
- Conditional distribution assessment
- Residual dependence diagnostics
- Predictive validation
<!-- PLUS:END:DOCUMENTATION -->
