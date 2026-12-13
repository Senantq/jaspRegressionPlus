# Conditional diagnostic primitives for Regression Plus and Mixed Models Plus.
# Copyright (C) 2026 Quentin Senant and contributors; GPL >= 2.
# No model fitting, package installation, or simulated response matrices here.
# mu is the component mean (success probability for binomial); phi is EDM
# dispersion, NB1 alpha, NB2 size or beta precision, according to family.
# precision weights are used only for continuous EDM distributions.
.rpRecycle <- function(x, n, name) {
  if (!is.numeric(x) || !length(x) || !length(x) %in% c(1L, n) || any(!is.finite(x)))
    stop(gettextf("Invalid %s in the conditional distribution.", name))
  rep_len(as.numeric(x), n)
}

.rpWithSeed <- function(seed, fun) {
  if (length(seed) != 1L || !is.finite(seed) || seed < 0 || seed > .Machine$integer.max || seed != floor(seed))
    stop(gettext("Invalid diagnostic seed."))
  had <- exists(".Random.seed", .GlobalEnv, inherits = FALSE)
  if (had) old <- get(".Random.seed", .GlobalEnv, inherits = FALSE)
  on.exit(if (had) assign(".Random.seed", old, .GlobalEnv) else
    if (exists(".Random.seed", .GlobalEnv, inherits = FALSE)) rm(".Random.seed", envir = .GlobalEnv), add = TRUE)
  set.seed(as.integer(seed))
  fun()
}

.rpFamilyName <- function(family) {
  if (identical(family, "Gamma")) return("gamma")
  if (identical(family, "inverse.gaussian")) return("inverseGaussian")
  if (grepl("^Negative Binomial", family, ignore.case = TRUE)) return("nbinom2")
  if (identical(family, "bernoulli")) return("binomial")
  family
}

.rpVarianceLabel <- function(family) switch(family,
  gaussian = "phi / w",
  gamma = "phi * mu^2 / w",
  inverseGaussian = "phi * mu^3 / w",
  poisson = "mu",
  binomial = "n * p * (1 - p)",
  nbinom1 = "mu * (1 + alpha)",
  nbinom2 = "mu + mu^2 / theta",
  beta = "mu * (1 - mu) / (1 + phi)",
  "")

.rpSupport <- function(y, family, trials = 1, zi = 0) {
  whole <- function(x) abs(x - round(x)) < 1e-7
  ok <- switch(family,
    gaussian = rep(TRUE, length(y)),
    gamma = , inverseGaussian = y > 0 | (y == 0 & zi > 0),
    beta = (y > 0 & y < 1) | (y == 0 & zi > 0),
    binomial = whole(y) & y >= 0 & y <= trials & whole(trials) & trials >= 1,
    poisson = , nbinom1 = , nbinom2 = whole(y) & y >= 0,
    stop(gettext("Conditional diagnostics are unavailable for this family.")))
  is.finite(y) & ok
}

# A numerically stable inverse-Gaussian CDF, without an extra dependency.
# F(y) = Phi(a) + exp(2/(phi*mu))*Phi(-b); the second term is
# phi_normal(a) times the Mills ratio at b. Use a continued fraction for b >= 8.
.rpInverseGaussianCDF <- function(y, mu, phi) {
  ans <- numeric(length(y)); k <- which(y > 0)
  if (!length(k)) return(ans)
  yy <- y[k]; mm <- mu[k]; dd <- phi[k]
  a <- (yy/mm - 1) / sqrt(dd*yy)
  b <- (yy/mm + 1) / sqrt(dd*yy)
  tail <- numeric(length(k)); small <- b < 8
  if (any(small)) tail[small] <- exp(2/(dd[small]*mm[small]) + stats::pnorm(-b[small], log.p = TRUE))
  if (any(!small)) {
    bb <- b[!small]; frac <- bb
    for (j in 12:1) frac <- bb + j/frac
    tail[!small] <- stats::dnorm(a[!small])/frac
  }
  ans[k] <- pmax(0, pmin(1, stats::pnorm(a) + tail))
  ans
}

.rpConditionalData <- function(y, mu, family, phi = 1, precision = 1, trials = 1,
                               zi = 0, seed = 42L) {
  family <- .rpFamilyName(family)
  n <- length(y)
  if (!is.numeric(y) || !is.null(dim(y)) || n < 1L || any(!is.finite(y)))
    stop(gettext("Conditional diagnostics require a finite fitted response vector."))
  mu <- .rpRecycle(mu, n, "mean"); phi <- .rpRecycle(phi, n, "dispersion")
  precision <- .rpRecycle(precision, n, "precision weights")
  trials <- .rpRecycle(trials, n, "trial sizes"); zi <- .rpRecycle(zi, n, "zero probabilities")
  if (any(phi <= 0 | precision <= 0 | zi < 0 | zi > 1))
    stop(gettext("Invalid dispersion, precision or zero probability."))
  continuousEDM <- family %in% c("gaussian", "gamma", "inverseGaussian")
  discrete <- family %in% c("binomial", "poisson", "nbinom1", "nbinom2")
  if (!continuousEDM && any(precision != 1)) stop(gettext("Unsupported non-unit likelihood weights."))
  if (family %in% c("gamma", "inverseGaussian", "nbinom1", "nbinom2") && any(mu <= 0) ||
      family == "poisson" && any(mu < 0) || family == "binomial" && any(mu < 0 | mu > 1) ||
      family == "beta" && any(mu <= 0 | mu >= 1))
    stop(gettext("Conditional means fall outside the domain of the family."))
  supported <- .rpSupport(y, family, trials, zi)
  if (any(!supported)) return(list(family = family, support = supported, n = n, valid = FALSE))
  if (discrete) y <- round(y)
  if (family == "binomial") trials <- round(trials)
  dispersion <- phi / precision
  componentMean <- if (family == "binomial") trials * mu else mu
  variance <- switch(family,
    gaussian = dispersion,
    gamma = dispersion * mu^2,
    inverseGaussian = dispersion * mu^3,
    poisson = mu,
    binomial = trials * mu * (1 - mu),
    nbinom1 = mu * (1 + phi),
    nbinom2 = mu + mu^2 / phi,
    beta = mu * (1 - mu) / (1 + phi))
  if (any(!is.finite(variance) | variance < 0)) stop(gettext("Invalid conditional variance."))
  cdf <- function(q) switch(family,
    gaussian = stats::pnorm(q, mu, sqrt(dispersion)),
    gamma = stats::pgamma(q, shape = 1 / dispersion, scale = mu * dispersion),
    inverseGaussian = .rpInverseGaussianCDF(rep_len(q, n), mu, dispersion),
    poisson = stats::ppois(q, mu),
    binomial = stats::pbinom(q, trials, mu),
    nbinom1 = stats::pnbinom(q, size = mu / phi, mu = mu),
    nbinom2 = stats::pnbinom(q, size = phi, mu = mu),
    beta = stats::pbeta(q, mu * phi, (1 - mu) * phi))
  hi <- (1 - zi) * cdf(y) + zi * (y >= 0)
  lo <- if (discrete) (1 - zi) * cdf(y - 1) + zi * (y > 0) else
    (1 - zi) * cdf(y) + zi * (y > 0)
  if (any(!is.finite(c(lo, hi))) || any(hi < lo - 1e-10))
    stop(gettext("The probability integral transform could not be calculated."))
  lo <- pmin(1, pmax(0, lo)); hi <- pmax(lo, pmin(1, hi))
  # Draw only for distributions with atoms; local RNG state is restored.
  pit <- if (discrete || any(zi > 0)) .rpWithSeed(seed, function() stats::runif(n, lo, hi)) else hi
  # Clipping is exclusively for the displayed normal residual, not PIT statistics.
  quantile <- stats::qnorm(pmin(1 - 1e-15, pmax(1e-15, pit)))
  mean <- (1 - zi) * componentMean
  var <- (1 - zi) * variance + zi * (1 - zi) * componentMean^2
  if (any(!is.finite(var) | var < 0)) stop(gettext("Invalid mixture variance."))
  pearson <- rep(NA_real_, n); positive <- var > 0
  pearson[positive] <- (y[positive] - mean[positive]) / sqrt(var[positive])
  if (any(!positive & abs(y - mean) > 1e-7)) stop(gettext("The response differs from a degenerate fitted distribution."))
  pzero <- if (discrete || any(zi > 0)) pmin(1, pmax(0, zi + (1 - zi) * if (discrete) cdf(0) else 0)) else NULL
  list(family = family, valid = TRUE, support = supported, n = n,
    y = y, mean = mean, variance = var, pearson = pearson, pit = pit,
    quantile = quantile, pzero = pzero, discrete = discrete, zi = any(zi > 0),
    individualBernoulli = family == "binomial" && all(trials == 1) && !any(zi > 0))
}

# Fitted-value bins keep identical predictions together. Bins are recomputed
# for each bootstrap refit; no arbitrary row order enters the calibration.
.rpMeanBins <- function(d, bins = 10L) {
  limits <- unique(stats::quantile(d$mean, seq(0, 1, length.out = bins + 1L), names = FALSE))
  if (length(limits) < 2L) return(NULL)
  id <- cut(d$mean, breaks = limits, include.lowest = TRUE, labels = FALSE)
  ok <- is.finite(d$pearson) & !is.na(id)
  if (!any(ok)) return(NULL)
  a <- rowsum(cbind(n = rep(1, sum(ok)), fitted = d$mean[ok], observed = d$y[ok], residual = d$pearson[ok]), id[ok])
  data.frame(n = a[, "n"], fitted = a[, "fitted"] / a[, "n"],
    observed = a[, "observed"] / a[, "n"], residual = a[, "residual"] / a[, "n"], row.names = NULL)
}

.rpConditionalMetrics <- function(d) {
  if (!isTRUE(d$valid)) stop(gettext("The response violates the support of the fitted family."))
  u <- sort(d$pit); n <- d$n
  cvm <- 1/(12*n) + sum((u - (seq_len(n) - .5)/n)^2)
  r <- d$pearson[is.finite(d$pearson)]
  b <- .rpMeanBins(d)
  zeroVar <- if (is.null(d$pzero)) NA_real_ else sum(d$pzero * (1 - d$pzero))
  zeroObserved <- if (is.null(d$pzero)) NA_real_ else sum(d$y == 0)
  zeroExpected <- if (is.null(d$pzero)) NA_real_ else sum(d$pzero)
  c(pit = cvm,
    meanPattern = if (!is.null(b) && nrow(b) >= 2L) sum(b$n * b$residual^2) else NA_real_,
    pearson = if (length(r)) mean(r^2) else NA_real_,
    zero = if (is.finite(zeroVar) && zeroVar > 0) abs(zeroObserved - zeroExpected) / sqrt(zeroVar) else NA_real_,
    observedZeros = zeroObserved, expectedZeros = zeroExpected,
    tails = mean(d$pit < .025 | d$pit > .975))
}

.rpDiagnosticRow <- function(check, hypothesis, statistic = NA_real_, reference = "", p = NA_real_, assessment = gettext("Descriptive only"))
  data.frame(check = check, hypothesis = hypothesis, statistic = as.numeric(statistic), reference = reference,
    p = as.numeric(p), assessment = assessment, stringsAsFactors = FALSE)

.rpPAssessment <- function(p, alpha) {
  if (!is.finite(p)) gettext("Not assessed") else if (p < alpha) gettext("Evidence of violation") else gettext("No violation detected")
}

.rpFastRows <- function(d, metrics = NULL) {
  row <- .rpDiagnosticRow
  out <- row(gettext("Response support"), gettext("All fitted responses belong to the family support"),
    sum(!d$support), "0", assessment = if (all(d$support)) gettext("Satisfied") else gettext("Violated"))
  if (!isTRUE(d$valid)) return(out)
  if (is.null(metrics)) metrics <- .rpConditionalMetrics(d)
  out <- rbind(out,
    row(gettext("Conditional distribution"), gettext("Uniform probability integral transform"), metrics[["pit"]], gettext("Cramer-von Mises distance; smaller is better")),
    row(gettext("Conditional mean"), gettext("No systematic Pearson residual pattern across fitted-value bins"), metrics[["meanPattern"]],
      gettext("Smaller is better"), assessment = if (is.finite(metrics[["meanPattern"]])) gettext("Descriptive only") else gettext("Not assessed")),
    row(gettext("Conditional variance"), if (d$zi) gettext("Variance of the fitted zero-inflated mixture") else paste0("Var(Y | X, b) = ", .rpVarianceLabel(d$family)),
      if (!d$individualBernoulli) metrics[["pearson"]] else NA_real_, gettext("Mean squared Pearson residual; target near 1"),
      assessment = if (d$individualBernoulli) gettext("No separate dispersion parameter") else if (is.finite(metrics[["pearson"]])) gettext("Descriptive only") else gettext("Not assessed")),
    row(gettext("Tail observations"), gettext("Proportion of PIT values outside [.025, .975]"), metrics[["tails"]], "0.05"))
  if (!is.null(d$pzero) && !d$individualBernoulli) out <- rbind(out,
    row(gettext("Zero frequency"), gettext("Observed number of zeros matches fitted zero probability"),
      metrics[["observedZeros"]], format(metrics[["expectedZeros"]], digits = 6, trim = TRUE)))
  rbind(out, row(gettext("Conditional independence"), gettext("No remaining dependence after model conditioning"),
    reference = gettext("Requires the sampling design or an explicit dependence diagnostic"), assessment = gettext("Not assessed")))
}
