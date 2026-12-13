# Regression Plus: numerical regression tests, no JASP GUI required.
# Run from the module root, in the R environment used by the module.
stopifnot(file.exists('R/generalizedlinearmodel.R'))
source('R/generalizedlinearmodel.R', local = TRUE)
failures <- character()
passed <- 0L
check <- function(label, code) {
  tryCatch({
    force(code)
    passed <<- passed + 1L
    cat('PASS:', label, '\n')
  }, error = function(e) {
    failures <<- c(failures, paste(label, conditionMessage(e), sep = ': '))
    cat('FAIL:', tail(failures, 1L), '\n')
  })
  invisible(NULL)
}
near <- function(actual, expected, tolerance = 1e-6) {
  x <- all.equal(unname(actual), unname(expected), tolerance = tolerance)
  if (!isTRUE(x)) stop(paste(x, collapse = '; '), call. = FALSE)
}
set.seed(2026)
n <- 360L
d <- data.frame(x = runif(n, -1, 1), g = factor(rep(c('a','b'), n/2)),
                cluster = factor(rep(seq_len(n/6), each = 6)),
                w = runif(n, .8, 1.2), trials = rep(16L,n))
d$y <- 5 + .8*d$x + .5*(d$g == 'b') + rnorm(n, sd = exp(.2 + .6*d$x))
d$positive <- rgamma(n, shape = 5, scale = exp(.3 + .2*d$x)/5)
d$counts <- rpois(n, exp(.8 + .3*d$x))
d$binary <- rbinom(n, 1, plogis(.2 + .4*d$x))
d$successes <- rbinom(n, d$trials, plogis(.2 + .4*d$x))
d$proportion <- d$successes/d$trials
f <- glm(y ~ x*g, data=d, family=gaussian())
profile <- data.frame(x=.4,g=factor('b',levels=levels(d$g)))

check('Gaussian R-squared, adjusted R-squared and explained deviance', {
  for (w in list(rep(1,n), d$w)) {
    a <- glm(y~x*g, data=d, weights=w, family=gaussian())
    b <- lm(y~x*g, data=d, weights=w)
    a0 <- glm(y~1, data=d, weights=w, family=gaussian())
    near(.glmGaussianR2(a), c(summary(b)$r.squared,summary(b)$adj.r.squared))
    near(.glmExplainedDeviance(a0,a),summary(b)$r.squared)
  }
  stopifnot(all(is.na(.glmGaussianR2(glm(counts~x,data=d,family=poisson())))))
})

for (fam in c('gaussian','gamma','inverseGaussian','poisson','binomial','bernoulli')) {
  check(paste('CDF, quantile and log-density:',fam), {
    pars <- switch(fam,
      gaussian=list(mu=10,phi=4,w=2,y=8,dist='norm',args=list(mean=10,sd=sqrt(2))),
      gamma=list(mu=10,phi=.2,w=2,y=8,dist='gamma',args=list(shape=10,scale=1)),
      inverseGaussian=list(mu=10,phi=.1,w=2,y=8,dist='invgauss',args=list(mean=10,dispersion=.05)),
      poisson=list(mu=4,phi=1,w=1,y=3,dist='pois',args=list(lambda=4)),
      binomial=list(mu=.4,phi=1,w=16,y=6,dist='binom',args=list(size=16,prob=.4)),
      bernoulli=list(mu=.4,phi=1,w=1,y=0,dist='binom',args=list(size=1,prob=.4)))
    ns <- if(fam=='inverseGaussian') 'statmod' else 'stats'
    for (op in c('cdf','quantile','logdensity')) {
      prefix <- switch(op,cdf='p',quantile='q',logdensity='d')
      args <- c(list(if(op=='quantile') .8 else pars$y),pars$args,
                if(op=='logdensity') list(log=TRUE))
      ref <- do.call(getExportedValue(ns,paste0(prefix,pars$dist)),args)
      got <- .glmNormDistribution(fam,pars$mu,pars$phi,pars$w,y=pars$y,prob=.8,what=op)
      near(got,ref)
    }
  })
}
check('Discrete mid-percentile and normal-equivalent score', {
  s <- .glmNormSummary('binomial',6,.4,1,16)
  p <- pbinom(6,16,.4)-.5*dbinom(6,16,.4)
  near(s['mid'],100*p); near(s['z'],qnorm(p))
  stopifnot(inherits(try(.glmNormSummary('binomial',17,.4,1,16),silent=TRUE),'try-error'))
})

check('Model-based coefficient covariance', near(.glmCovarianceMatrix(f,d,list(glmCovariance='model')),vcov(f)))
for (m in c('HC0','HC1','HC2','HC3','HC4','cluster')) {
  check(paste('Covariance against sandwich:',m), {
    if (!requireNamespace('sandwich',quietly=TRUE)) stop('Install the optional validation package sandwich in this R environment.')
    for (fit in list(f, glm(counts~x*g,data=d,family=poisson()), glm(binary~x*g,data=d,family=binomial()))) {
      got <- .glmCovarianceMatrix(fit,d,list(glmCovariance=m,glmCluster='cluster'))
      ref <- if(m=='cluster') sandwich::vcovCL(fit,cluster=d$cluster,type='HC1') else sandwich::vcovHC(fit,type=m)
      near(got,ref,1e-5)
    }
  })
}
check('Conditional means and design matrix', {
  near(.glmNormPredictions(f,profile,0)$mu,predict(f,profile,type='response'))
})
check('Average marginal slope with interaction', {
  a <- .glmPopulationEffects(f,d,list(glmAMEVar='x',glmAMEMeasure='difference',glmAMETarget='observed'))
  near(a$estimate,coef(f)['x']+mean(d$g=='b')*coef(f)['x:gb'],1e-5)
})
check('Analytical Gaussian percentile confidence interval', {
  x <- model.matrix(delete.response(terms(f)),profile,contrasts.arg=f$contrasts,xlev=f$xlevels)
  phi <- summary(f)$dispersion
  z <- (6-drop(x%*%coef(f)))/sqrt(phi)
  se <- sqrt(drop(x%*%vcov(f)%*%t(x))/phi+z^2/(2*df.residual(f)))
  ci <- .glmDeltaIndividual(f,profile,0,1,6,'gaussian',NULL,.95)
  near(ci[,'percentile'],100*pnorm(z+c(-1,1)*qnorm(.975)*se),1e-5)
  near(ci[,'T'],50+10*ci[,'z']); near(ci[,'standard'],100+15*ci[,'z'])
})
check('Gaussian variable dispersion: independent profile likelihood', {
  dm <- .glmDispersionML(f,d,'x')
  X <- model.matrix(f); Z <- model.matrix(~x,d)
  # For a fixed gamma, the Gaussian ML beta is exactly weighted least squares.
  prof <- function(gamma) {
    phi <- exp(drop(Z%*%gamma))
    beta <- lm.wfit(X,d$y,1/phi)$coefficients
    -sum(dnorm(d$y,drop(X%*%beta),sqrt(phi),log=TRUE))
  }
  ref <- optim(c(log(mean(residuals(f)^2)),0),prof,method='BFGS',control=list(reltol=1e-11))
  stopifnot(ref$convergence==0L)
  near(dm$logLik,-ref$value,1e-6)
  near(dm$gamma,ref$par,1e-3)
  near(exp(dm$null$gamma[1]),mean(residuals(f)^2),1e-3)
})
check('Grouped cross-validation: independent refits and no leakage', {
  opts <- list(family='gaussian',glmCVFolds=5L,glmCVRepeats=2L,glmCVGroup='cluster',glmCVSeed=42L)
  a <- .glmCrossValidation(f,d,opts)
  stopifnot(nrow(a$predictions)==2*n,identical(a,.glmCrossValidation(f,d,opts)))
  for (r in 1:2) {
    pr <- a$predictions[a$predictions$repetition==r,]
    stopifnot(identical(as.character(pr$row),rownames(d)),all(vapply(split(pr$fold,d$cluster),function(x)length(unique(x))==1L,logical(1))))
    for (k in unique(pr$fold)) {
      hold <- pr$fold==k
      ref <- glm(y~x*g,data=d[!hold,],family=gaussian())
      near(pr$predicted[hold],predict(ref,d[hold,],type='response'))
    }
  }
})
check('Grouped binomial cross-validation: predictions in counts', {
  fit <- glm(proportion~x+g,data=d,weights=trials,family=binomial())
  a <- .glmCrossValidation(fit,d,list(family='binomial',glmCVFolds=5L))
  near(a$predictions$observed,d$successes)
  stopifnot(all(a$predictions$predicted>=0 & a$predictions$predicted<=d$trials))
})
check('Variable-dispersion cross-validation: held-out likelihood and predictions', {
  opts <- list(family='gaussian',glmCVFolds=3L,glmCVRepeats=1L,glmCVSeed=42L,
               glmCVModel='variable',glmVariableDispersion=TRUE,glmDispersionPredictors='x',covariates='x',factors='g')
  a <- .glmCrossValidation(f,d,opts); p <- a$predictions
  stopifnot(nrow(p)==n,all(is.finite(p$dispersion)),all(p$dispersion>0))
  near(a$metrics[1,'NLL'],-mean(dnorm(d$y,p$predicted,sqrt(p$dispersion),log=TRUE)))
  for(k in unique(p$fold)) {
    hold <- p$fold==k; train <- d[!hold,]
    ref <- glm(y~x*g,data=train,family=gaussian())
    dm <- .glmDispersionML(ref,train,'x')
    pred <- .glmNormPredictions(ref,d[hold,],0,dm)
    near(p$predicted[hold],pred$mu,1e-3); near(p$dispersion[hold],pred$phi,1e-3)
  }
})
check('Q-Q pointwise and simultaneous envelopes: ordered finite limits and reproducibility', {
  fit <- glm(counts~x,data=d,family=poisson())
  seed <- .Random.seed
  for (type in c('pointwise','global')) {
    a <- .glmQQEnvelopeData(fit,'poisson',99L,42L,.95,type,'quantile')
    stopifnot(nrow(a)==n,all(is.finite(as.matrix(a))),all(a$lower<=a$upper),!is.unsorted(a$x),!is.unsorted(a$y))
    stopifnot(identical(a,.glmQQEnvelopeData(fit,'poisson',99L,42L,.95,type,'quantile')))
  }
  stopifnot(identical(seed,.Random.seed))
})
check('Compact parametric CI exports', {
  for(p in c(2L,10L,25L)) {
    beta <- setNames(rep(.1,p),c('(Intercept)',paste0('x',seq_len(p-1L))))
    spec <- list(theta=c(beta,log(2)),p=p,variable=FALSE,discrete=FALSE,V=diag(p+1L)*.01)
    base <- .glmExportFormulas(beta,names(beta),'identity','gaussian',2,format='excel')
    out <- .glmAppendDeltaExport(base,spec,names(beta),'identity','gaussian',FALSE,FALSE,'excel',NULL,.95)
    stopifnot(nrow(out)-nrow(base)==5L,!anyDuplicated(out$location),all(nchar(out$formula)<8192L))
  }
})
check('Execute exported R confidence interval formulas', {
  fit <- glm(y~x,data=d,family=gaussian()); phi <- summary(fit)$dispersion
  s <- .glmParametricSpec(fit,'gaussian')
  r <- .glmExportFormulas(coef(fit),names(coef(fit)),'identity','gaussian',phi,format='r')
  r <- .glmAppendDeltaExport(r,s,names(coef(fit)),'identity','gaussian',FALSE,FALSE,'r',NULL,.95)
  r <- .glmAppendScoreExport(r,'gaussian','r')
  e <- new.env(parent=globalenv()); inputs <- c(y=6,x2=.4)
  for(i in seq_len(nrow(r))) {
    if(grepl(' <- NA_real_$',r$formula[i])) assign(r$location[i],inputs[[r$location[i]]],envir=e)
    else eval(parse(text=r$formula[i]),envir=e)
  }
  ci <- .glmDeltaIndividual(fit,data.frame(x=.4),0,1,6,'gaussian',NULL,.95)
  near(e$percentile_ci,ci[,'percentile'],1e-5); near(e$T_score_ci,ci[,'T'],1e-5)
})
check('Wrapper formal arguments', {
  e <- new.env(); sys.source('R/generalizedlinearmodelWrapper.R',envir=e)
  args <- names(formals(e$GeneralizedLinearModel))
  stopifnot(all(c('equationTable','distributionTable','formulaExport','glmCovariance','glmPercentilePlot','glmIndividualCI','glmVariableDispersion','glmCV','glmPlotTheme','glmQQEnvelope','glmExportIndividualCI') %in% args))
})
check('Chi-square goodness-of-fit availability', {
  dat <- data.frame(y = rep(c(0, 1), 20), x = rep(c(-1, 1), each = 20))
  bern <- glm(y ~ 1, data = dat, family = binomial())
  stopifnot(!.glmChiSquareGofAvailable(bern, 'bernoulli'),
            !.glmChiSquareGofAvailable(bern, 'binomial'),
            !.glmChiSquareGofAvailable(f, 'gaussian'))
  dense <- glm(cbind(rep(10, 20), rep(10, 20)) ~ 1, family = binomial())
  sparse <- glm(cbind(rep(1, 20), rep(19, 20)) ~ 1, family = binomial())
  pois_dense <- glm(rep(c(9, 11), 10) ~ 1, family = poisson())
  pois_sparse <- glm(rep(c(0, 2), 10) ~ 1, family = poisson())
  pois_weighted <- glm(rep(c(9, 11), 10) ~ 1, family = poisson(), weights = rep(2, 20))
  stopifnot(.glmChiSquareGofAvailable(dense, 'binomial'),
            !.glmChiSquareGofAvailable(sparse, 'binomial'),
            .glmChiSquareGofAvailable(pois_dense, 'poisson'),
            !.glmChiSquareGofAvailable(pois_sparse, 'poisson'),
            !.glmChiSquareGofAvailable(pois_weighted, 'poisson'))
})
cat('\n',passed,'passed;',length(failures),'failed.\n',sep=' ')
if(length(failures)) stop(paste(c('Validation failures:',failures),collapse='\n'),call.=FALSE)
