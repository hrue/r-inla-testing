source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/verify-stack-spde/common.R")
eo <- src_env("marginal.R"); en <- src_env("marginal.R")
en$inla.dmarginal <- function(x, marginal, log = FALSE) {
  f <- inla.sfmarginal(inla.smarginal(marginal))
  inside <- x >= f[["range"]][[1L]] & x <= f[["range"]][[2L]]
  d <- rep(if (log) -Inf else 0.0, length(x))
  if (any(inside)) { v <- f[["fun"]](x[inside]); d[inside] <- if (log) v else exp(v) }
  d
}
environment(en$inla.dmarginal) <- en
xg <- seq(-3, 3, length.out = 43); m <- cbind(x = xg, y = dnorm(xg))
xx <- seq(-3.5, 3.5, length.out = 128)
stopifnot(identical(eo$inla.dmarginal(xx, m), en$inla.dmarginal(xx, m)))
to <- mtime(function() for (i in 1:500) eo$inla.dmarginal(xx, m), 3) / 500
tn <- mtime(function() for (i in 1:500) en$inla.dmarginal(xx, m), 3) / 500
cat(sprintf("dmarginal on 128 pts (inla.merge grid): old %.3f ms new %.3f ms (%.1fx)\n", 1e3 * to, 1e3 * tn, to / tn))
