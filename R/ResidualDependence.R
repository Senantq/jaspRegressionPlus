# Shared descriptive residual dependence calculations for Plus modules.
# No model refits, simulations, or quadratic pair matrices.
.plusPairCorrelation <- function(x, y) {
  keep <- is.finite(x) & is.finite(y)
  x <- x[keep]; y <- y[keep]
  n <- length(x)
  if (n < 3L) return(c(pairs = n, correlation = NA_real_))
  x <- x - mean(x); y <- y - mean(y)
  den <- sqrt(sum(x^2) * sum(y^2))
  c(pairs = n, correlation = if (is.finite(den) && den > 0) sum(x*y)/den else NA_real_)
}

# Pearson correlation across all directed pairs of distinct observations
# sharing a group. Use sufficient statistics, not explicit pair enumeration.
.plusWithinGroupCorrelation <- function(residual, group) {
  keep <- is.finite(residual) & !is.na(group)
  r <- residual[keep]; g <- as.character(group[keep])
  if (!length(r)) return(c(groups=0, pairs=0, correlation=NA_real_))
  r <- r - mean(r)
  a <- rowsum(cbind(n=rep(1,length(r)), s=r, ss=r^2), g, reorder=FALSE)
  a <- a[a[,"n"] >= 2, , drop=FALSE]
  n <- a[,"n"]; s <- a[,"s"]; ss <- a[,"ss"]
  np <- sum(n*(n-1))
  if (np < 3) return(c(groups=nrow(a),pairs=np,correlation=NA_real_))
  m <- sum((n-1)*s)/np
  v <- sum((n-1)*ss)/np - m^2
  cov <- sum(s^2-ss)/np - m^2
  c(groups=nrow(a), pairs=np, correlation=if(is.finite(v) && v>0) max(-1,min(1,cov/v)) else NA_real_)
}

# Lag is observation position, NOT elapsed time. The order must be explicit.
# Reject entire groups with tied/invalid ordering values; do not silently break ties.
.plusLagCorrelation <- function(residual, group, orderValue, maxLag=10L) {
  stopifnot(length(residual)==length(group),length(group)==length(orderValue))
  if(length(maxLag)!=1L || !is.finite(maxLag) || maxLag!=floor(maxLag) || maxLag<1 || maxLag>100)
    stop(gettext("Choose an integer maximum lag between 1 and 100."))
  g <- as.character(group); r <- as.numeric(residual)
  if (!is.numeric(orderValue)) stop(gettext("The order variable must be numeric."))
  o <- as.numeric(orderValue)
  validGroup <- !is.na(g)
  bad <- unique(g[validGroup & (!is.finite(o) | !is.finite(r))])
  # Two-column duplication avoids collisions from pasted group names/order values.
  a <- data.frame(g=g[validGroup], order=o[validGroup])
  bad <- union(bad, a$g[duplicated(a) | duplicated(a,fromLast=TRUE)])
  keep <- validGroup & !g %in% bad
  ix <- which(keep); ix <- ix[order(g[ix],o[ix])]
  r <- r[ix]; g <- g[ix]
  size <- if(length(g)) as.integer(table(g)) else integer()
  L <- if(length(size)) min(as.integer(maxLag),max(size)-1L) else 0L
  out <- data.frame(lag=integer(),pairs=numeric(),correlation=numeric())
  if(L>=1L) {
    out <- do.call(rbind,lapply(seq_len(L),function(k) {
      i <- seq_len(length(r)-k); j <- i+k
      same <- g[i]==g[j]
      v <- .plusPairCorrelation(r[i[same]],r[j[same]])
      data.frame(lag=k,pairs=unname(v["pairs"]),correlation=unname(v["correlation"]))
    }))
  }
  list(data=out,excludedGroups=length(bad),includedGroups=sum(size>=2L))
}

.plusDrawLagCorrelation <- function(data) {
  ggplot2::ggplot(data,ggplot2::aes(x=lag,y=correlation))+
    ggplot2::geom_hline(yintercept=0,linetype=2)+
    ggplot2::geom_segment(ggplot2::aes(xend=lag,yend=0),na.rm=TRUE)+
    ggplot2::geom_point(na.rm=TRUE)+
    ggplot2::scale_x_continuous(breaks=pretty(data$lag))+
    ggplot2::coord_cartesian(ylim=c(-1,1))+
    ggplot2::labs(x=gettext("Lag (included observation positions)"),y=gettext("Lagged residual correlation"),
      caption=gettext("Descriptive reference; no independence test or confidence limits."))+
    ggplot2::theme_bw()
}
