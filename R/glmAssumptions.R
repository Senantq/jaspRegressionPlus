# Conditional assumption summaries: one analytical pass, optional calibrated
# classical-GLM bootstrap. No dependency on an external diagnostic package.
.glmAssumptionAlpha <- function(options) {
  alpha <- .glmOption(options, "glmAssumptionAlpha", .05)
  if (!is.numeric(alpha) || length(alpha) != 1L || !is.finite(alpha) || alpha <= 0 || alpha >= 1)
    stop(gettext("The diagnostic significance threshold must lie between 0 and 1."))
  alpha
}

.glmConditionalInput <- function(y, mu, phi, w, fam, seed) {
  keep <- w > 0
  if (any(!is.finite(w) | w < 0) || !any(keep)) stop(gettext("Invalid prior weights."))
  n <- length(y)
  mu <- .rpRecycle(mu, n, "mean")[keep]; phi <- .rpRecycle(phi, n, "dispersion")[keep]
  y <- y[keep]; w <- w[keep]
  if (fam %in% c("poisson", "bernoulli") && any(w != 1))
    stop(gettext("Unit weights are required for these conditional count diagnostics."))
  grouped <- fam == "binomial"
  .rpConditionalData(y = if (grouped) y * w else y, mu = mu, family = fam, phi = phi,
    precision = if (fam %in% c("gaussian", "gamma", "inverseGaussian")) w else 1,
    trials = if (grouped) w else 1, seed = seed)
}

.glmAssumptionRows <- function(fit, dataset, options, dispersion = NULL) {
  fam <- if (options[["family"]] == "bernoulli") "bernoulli" else .glmNormFamily(fit)
  row <- .rpDiagnosticRow
  conv <- isTRUE(fit$converged)
  full <- all(is.finite(stats::coef(fit))) && fit$rank == length(stats::coef(fit))
  out <- rbind(
    row(gettext("Convergence"), gettext("Fitting algorithm reports convergence"), as.numeric(conv), "1",
      assessment = if (conv) gettext("Satisfied") else gettext("Violated")),
    row(gettext("Design rank"), gettext("All fitted coefficients are estimable"), fit$rank,
      as.character(length(stats::coef(fit))), assessment = if (full) gettext("Satisfied") else gettext("Violated")))
  if (!conv || !full) return(out)
  if (fam %in% c("binomial", "bernoulli")) {
    boundary <- isTRUE(fit$boundary) || any(stats::fitted(fit) < 1e-8 | stats::fitted(fit) > 1 - 1e-8)
    out <- rbind(out, row(gettext("Binomial boundary / separation"),
      gettext("Finite estimates and no numerical boundary warning"), as.numeric(boundary), "0",
      assessment = if (boundary) gettext("Potential issue") else gettext("No boundary flag; separation not formally tested")))
  }
  discrete <- fam %in% c("poisson", "binomial", "bernoulli")
  w <- fit$prior.weights; if (is.null(w)) w <- rep(1, length(fit$y))
  if (is.null(dispersion)) {
    mu <- stats::fitted(fit)
    phi <- if (discrete) 1 else summary(fit)$dispersion
  } else {
    data <- .glmAlignedData(fit, dataset)
    offset <- if (is.null(fit$offset)) rep(0, length(fit$y)) else fit$offset
    pred <- .glmNormPredictions(fit, data, offset, dispersion)
    mu <- pred$mu; phi <- pred$phi
  }
  seed <- if (isTRUE(options[["setSeed"]])) .glmOption(options, "seed", 1L) else 42L
  d <- .glmConditionalInput(fit$y, mu, phi, w, fam, seed)
  diagnostics <- .rpFastRows(d)
  diagnostics$hypothesis <- sub("Var(Y | X, b)", "Var(Y | X)", diagnostics$hypothesis, fixed = TRUE)
  if (!is.null(dispersion)) {
    j <- diagnostics$check == gettext("Conditional variance")
    diagnostics$hypothesis[j] <- sub("phi", "phi(X)", diagnostics$hypothesis[j], fixed = TRUE)
  }
  # The same conservative eligibility rule as the existing model-fit table.
  # Do not use the asymptotic saturated-model test on individual Bernoulli or sparse counts.
  if (isTRUE(d$valid) && is.null(dispersion) && .glmChiSquareGofAvailable(fit, fam)) {
    statistic <- sum(d$pearson^2)
    p <- stats::pchisq(statistic, fit$df.residual, lower.tail = FALSE)
    diagnostics <- rbind(diagnostics, row(gettext("Pearson goodness of fit"),
      gettext("Adequate fit under the count-family mean and variance"), statistic,
      gettextf("Chi-square, df = %s", fit$df.residual), p, .rpPAssessment(p, .glmAssumptionAlpha(options))))
  }
  rbind(out, diagnostics)
}

.glmAssumptionOverview <- function(jaspResults, fit, dataset, options, dispersion) {
  if (!isTRUE(options[["glmAssumptionSummary"]]) || is.null(fit) || is.null(jaspResults[["diagnosticsContainer"]])) return()
  box <- createJaspContainer(gettext("Conditional Assumptions")); box$position <- 14
  box$dependOn(optionsFromObject = jaspResults[["modelSummary"]], options =
    c("glmAssumptionSummary", "glmAssumptionAlpha", "glmDispersionCheck", "glmVariableDispersion", "glmDispersionPredictors", "setSeed", "seed"))
  jaspResults[["diagnosticsContainer"]][["conditionalAssumptions"]] <- box
  one <- function(title, dm, key) {
    tab <- createJaspTable(title); box[[key]] <- tab
    tryCatch({
      ans <- .glmAssumptionRows(fit, dataset, options, dm)
      .glmAddData(tab, ans, c(gettext("Check"), gettext("Assumption / criterion"), gettext("Statistic"),
        gettext("Reference"), gettext("p"), gettext("Assessment")), "p")
      tab$addFootnote(gettext("Satisfied/violated refers to directly checked structural or numerical criteria. Descriptive indicators have no calibrated threshold. A non-significant test is not evidence that an assumption holds."))
      tab$addFootnote(gettext("PIT and variance checks use fitted conditional distributions. Dependence, misspecified predictors and links may affect the same diagnostics."))
      if (is.null(dm) && isTRUE(options[["glmDispersionCheck"]]))
        tab$addFootnote(gettext("See the separate calibrated bootstrap table. It reuses one refit for all selected discrepancy statistics."))
      if (!is.null(dm)) tab$addFootnote(gettext("Joint mean/dispersion estimates. These plug-in diagnostics are descriptive; the classical bootstrap does not assess this joint model."))
    }, error = function(e) tab$setError(conditionMessage(e)))
  }
  one(gettext("Classical GLM"), NULL, "classical")
  if (isTRUE(options[["glmVariableDispersion"]])) {
    if (!is.null(dispersion) && is.null(dispersion$error)) one(gettext("Variable Dispersion GLM"), dispersion, "variable")
    else {
      tab <- createJaspTable(gettext("Variable Dispersion GLM")); box[["variable"]] <- tab
      tab$setError(gettext("The variable dispersion model is unavailable."))
    }
  }
}

# One refit per simulated sample; retain only a small vector of statistics.
# Reference distributions account for re-estimating the classical GLM.
.glmAssumptionBootstrap <- function(fit, fam, B, seed) {
  if (length(B) != 1L || !is.finite(B) || B < 99L || B > 9999L || B != floor(B))
    stop(gettext("Choose between 99 and 9999 bootstrap simulations."))
  d <- .glmDiagnosticData(fit)
  if (!isTRUE(fit$converged) || d$rank != ncol(d$x) || d$df <= 0 || any(!is.finite(stats::coef(fit))))
    stop(gettext("Bootstrap diagnostics require a converged, full-rank model with positive residual degrees of freedom."))
  fixed <- fam %in% c("poisson", "binomial", "bernoulli")
  individual <- fam == "bernoulli" || (fam == "binomial" && all(d$w == 1))
  phi <- if (fixed) 1 else sum(.glmPearsonSquares(d$y, d$mu, d$w, d$family)) / d$df
  pitSeed <- as.integer((as.double(seed) + 1) %% .Machine$integer.max)
  discrepancies <- function(y, mu, df) {
    sq <- .glmPearsonSquares(y, mu, d$w, d$family)
    ph <- if (fixed) 1 else sum(sq) / df
    cd <- .glmConditionalInput(y, mu, ph, d$w, fam, pitSeed)
    m <- .rpConditionalMetrics(cd)
    c(pit = unname(m[["pit"]]), meanPattern = unname(m[["meanPattern"]]),
      dispersion = if (individual) NA_real_ else if (fixed) sum(sq) / df else .glmVarianceStructureStatistic(sq, d$x),
      zero = if (individual) NA_real_ else unname(m[["zero"]]))
  }
  observed <- discrepancies(d$y, d$mu, d$df)
  n <- length(d$y); control <- if (is.null(fit$control)) stats::glm.control() else fit$control
  if (!is.finite(phi) || phi <= 0) stop(gettext("Invalid fitted dispersion."))
  one <- function() {
    y <- switch(fam,
      gaussian = stats::rnorm(n, d$mu, sqrt(phi / d$w)),
      gamma = stats::rgamma(n, d$w / phi, scale = d$mu * phi / d$w),
      inverseGaussian = statmod::rinvgauss(n, mean = d$mu, dispersion = phi / d$w),
      poisson = stats::rpois(n, d$mu), bernoulli = stats::rbinom(n, 1, d$mu),
      binomial = stats::rbinom(n, d$w, d$mu) / d$w)
    refit <- suppressWarnings(stats::glm.fit(x = d$x, y = y, weights = d$w, offset = d$offset,
      family = d$family, control = control, intercept = d$intercept, start = stats::coef(fit)))
    if (!isTRUE(refit$converged) || refit$rank != d$rank || refit$df.residual <= 0 ||
        any(!is.finite(refit$coefficients))) return(rep(NA_real_, length(observed)))
    discrepancies(y, refit$fitted.values, refit$df.residual)
  }
  sim <- .rpWithSeed(seed, function() vapply(seq_len(B), function(i)
    tryCatch(one(), error = function(e) rep(NA_real_, length(observed))), numeric(length(observed))))
  valid <- rowSums(is.finite(sim)); med <- p <- rep(NA_real_, length(observed))
  for (i in seq_along(observed)) {
    if (!is.finite(observed[i]) || valid[i] < ceiling(.95 * B)) next
    s <- sim[i, is.finite(sim[i, ])]; med[i] <- stats::median(s)
    upper <- (1 + sum(s >= observed[i])) / (length(s) + 1)
    if (names(observed)[i] == "dispersion" && fixed) {
      lower <- (1 + sum(s <= observed[i])) / (length(s) + 1)
      p[i] <- min(1, 2 * min(upper, lower))
    } else p[i] <- upper
  }
  labels <- c(gettext("Conditional distribution (PIT Cramer-von Mises)"),
    gettext("Conditional mean (fitted-value bins)"),
    if (fixed) gettext("Under-/overdispersion (Pearson ratio)") else gettext("Constant dispersion across the fitted design"),
    gettext("Zero frequency (absolute standardized discrepancy)"))
  data.frame(check = labels, observed = unname(observed), reference = med, p = p, valid = valid,
    stringsAsFactors = FALSE)
}

.glmDispersionDiagnostics <- function(jaspResults, fit, options, position) {
  if (!isTRUE(.glmOption(options, "glmDispersionCheck", FALSE))) return()
  tab <- createJaspTable(gettext("Calibrated Conditional Assumption Checks (Classical GLM)")); tab$position <- position
  keys <- c("glmDispersionCheck", "glmDispersionSimulations", "seed", "setSeed")
  tab$dependOn(optionsFromObject = jaspResults[["modelSummary"]], options = c(keys, "glmAssumptionAlpha"))
  jaspResults[["diagnosticsContainer"]][["dispersionDiagnostics"]] <- tab
  tryCatch({
    B <- .glmOption(options, "glmDispersionSimulations", 499L)
    seed <- if (isTRUE(.glmOption(options, "setSeed", FALSE))) .glmOption(options, "seed", 1L) else 42L
    state <- jaspResults[["glmAssumptionBootstrapState"]]
    if (is.null(state)) {
      state <- createJaspState()
      state$dependOn(optionsFromObject = jaspResults[["modelSummary"]], options = keys)
      fam <- if (options[["family"]] == "bernoulli") "bernoulli" else .glmNormFamily(fit)
      state$object <- .glmAssumptionBootstrap(fit, fam, B, seed)
      jaspResults[["glmAssumptionBootstrapState"]] <- state
    }
    ans <- state$object
    alpha <- .glmAssumptionAlpha(options)
    ans$assessment <- vapply(ans$p, .rpPAssessment, character(1), alpha = alpha)
    .glmAddData(tab, ans, c(gettext("Check"), gettext("Statistic"), gettext("Bootstrap median"), gettext("p"),
      gettext("Valid refits"), gettext("Assessment")), "p")
    tab$addFootnote(gettextf("%1$s requested refits; one simulated sample and one refit per replicate. Seed: %2$s; alpha: %3$s.", B, seed, alpha))
    tab$addFootnote(gettext("P-values are exploratory, unadjusted, and assume independent observations. A non-significant result is not proof of adequacy. A test is withheld when inapplicable or fewer than 95% of its refits yield valid statistics."))
    tab$addFootnote(gettext("Individual Bernoulli data have no separate dispersion parameter; a separate zero-frequency test is redundant. The constant-dispersion check requires variation across the fitted design."))
  }, error = function(e) tab$setError(conditionMessage(e)))
}
