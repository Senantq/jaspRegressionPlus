# Shared by Regression Plus and Mixed Models Plus. GPL >= 2.
# Runtime inference for a full-rank glm with aligned cluster identifiers.
.plusClusterCovariance <- function(fit, clusters) {
  if (!inherits(fit, "glm") || !isTRUE(fit$converged) || isTRUE(fit$boundary) ||
      fit$rank != length(stats::coef(fit)) || !length(stats::coef(fit)) ||
      any(!is.finite(stats::coef(fit))) || stats::df.residual(fit) <= 0 ||
      any(!is.finite(fit$prior.weights)) || any(fit$prior.weights <= 0))
    stop(gettext("Cluster-robust inference requires a converged, full-rank GLM with positive weights and residual degrees of freedom."))
  clusters <- as.data.frame(clusters, stringsAsFactors=FALSE)
  if (nrow(clusters) != stats::nobs(fit) || anyNA(clusters) || !ncol(clusters))
    stop(gettext("Select complete cluster identifiers aligned with the fitted observations."))
  # The number of intersections grows exponentially with the number of dimensions.
  if (ncol(clusters) > 4L) stop(gettext("Select at most four cluster dimensions."))
  counts <- vapply(clusters, function(x) length(unique(x)), integer(1))
  if (any(counts < 2L)) stop(gettext("Each cluster dimension must contain at least two distinct clusters."))
  V <- sandwich::vcovCL(fit, cluster=clusters, type="HC1", cadjust=TRUE, fix=FALSE, multi0=FALSE)
  b <- stats::coef(fit)
  if (!identical(dim(V), rep(length(b),2L)) || any(!is.finite(V)))
    stop(gettext("The cluster covariance could not be estimated."))
  if (!is.null(rownames(V))) V <- V[names(b),names(b),drop=FALSE]
  V <- (V+t(V))/2
  dimnames(V) <- list(names(b),names(b))
  ev <- eigen(V, symmetric=TRUE, only.values=TRUE)$values
  tol <- max(abs(ev))*sqrt(.Machine$double.eps)
  if (any(ev < -tol) || any(diag(V) <= 0))
    stop(gettext("The cluster covariance is indefinite or has non-positive variances. Review cluster dimensions, sample size and model specification; no automatic eigenvalue correction has been applied."))
  list(vcov=V, counts=counts, few=any(counts < 30L))
}

.plusClusterWaldTerms <- function(fit,V) {
  a <- attr(stats::model.matrix(fit),"assign")
  labs <- attr(stats::terms(fit),"term.labels")
  if (!length(labs)) return(NULL)
  b <- stats::coef(fit)
  do.call(rbind,lapply(seq_along(labs),function(i) {
    j <- which(a==i); W <- V[j,j,drop=FALSE]; q <- length(j)
    stat <- if(q && qr(W)$rank==q) tryCatch(as.numeric(crossprod(b[j],solve(W,b[j]))),error=function(e) NA_real_) else NA_real_
    if (!is.finite(stat) || stat < 0) stat <- NA_real_
    data.frame(term=labs[i],df=q,chiSquare=stat,p=stats::pchisq(stat,q,lower.tail=FALSE))
  }))
}
