source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/verify-stack-spde/common.R")
eo <- src_env(c("spde.common.R", "spde2.R", "marginal.R"))
en <- src_env(c("spde.common.R", "spde2.R", "marginal.R"))
local({
  inla.regex.match <- function(x, match) vapply(strsplit(x, match), function(s) s[1L], "") == ""
  inla.extract.el.matrix <- function(M, match, by.row = TRUE, ...) {
    if (by.row) M[inla.regex.match(rownames(M), match), , drop = FALSE]
    else M[, inla.regex.match(colnames(M), match), drop = FALSE]
  }
  inla.extract.el.data.frame <- inla.extract.el.matrix
  inla.extract.el.list <- function(M, match, ...) M[inla.regex.match(names(M), match)]
  inla.dmarginal <- function(x, marginal, log = FALSE) {
    f <- inla.sfmarginal(inla.smarginal(marginal))
    inside <- x >= f[["range"]][[1L]] & x <= f[["range"]][[2L]]
    d <- rep(if (log) -Inf else 0.0, length(x))
    if (any(inside)) { v <- f[["fun"]](x[inside]); d[inside] <- if (log) v else exp(v) }
    d
  }
}, envir = en)
## S3 dispatch: inla.extract.el calls UseMethod, which looks up methods in the
## calling env of the generic (en) first, so en's methods are used.
set.seed(1)
bnd <- matrix(c(0, 0, 1, 0, 1, 1, 0, 1), 4, 2, byrow = TRUE)
for (me in c(0.1, 0.05)) {
  mesh <- fm_mesh_2d(loc.domain = bnd, max.edge = c(me, 4 * me), offset = c(0.02, 0.1))
  sp <- eo$inla.spde2.matern(mesh, B.tau = cbind(0, 1, 0, mesh$loc[, 1]), B.kappa = cbind(0, 0, 1, 0))
  blc <- rownames(sp$param.inla$BLC)
  xg <- seq(-3, 3, length.out = 43); marg <- cbind(x = xg, y = dnorm(xg))
  hyp <- data.frame(mean = 1:3, row.names = paste0("Theta", 1:3, " for field"))
  fake <- structure(list(
    summary.random = list(field = data.frame(ID = 1:mesh$n)),
    summary.hyperpar = hyp,
    marginals.hyperpar = setNames(rep(list(marg), 3), rownames(hyp)),
    marginals = list(hyperpar = TRUE),
    summary.spde2.blc = list(field = data.frame(mean = rnorm(length(blc)), sd = 1)),
    marginals.spde2.blc = list(field = rep(list(marg), length(blc)))), class = "inla")
  ro <- eo$inla.spde2.result(fake, "field", sp, do.transform = FALSE)
  rn <- en$inla.spde2.result(fake, "field", sp, do.transform = FALSE)
  to <- mtime(function() eo$inla.spde2.result(fake, "field", sp, do.transform = FALSE), 3)
  tn <- mtime(function() en$inla.spde2.result(fake, "field", sp, do.transform = FALSE), 3)
  cat(sprintf("mesh %d nodes, BLC %d rows | do.transform=FALSE old %.0f ms new %.0f ms (%.1fx) identical=%s\n",
              mesh$n, length(blc), 1e3 * to, 1e3 * tn, to / tn, identical(ro, rn)))
  if (mesh$n < 400) {
    to <- system.time(ro <- eo$inla.spde2.result(fake, "field", sp, do.transform = TRUE))[[3]]
    tn <- system.time(rn <- en$inla.spde2.result(fake, "field", sp, do.transform = TRUE))[[3]]
    cat(sprintf("   do.transform=TRUE old %.2f s new %.2f s (%.1fx) identical=%s size %.0f MB\n",
                to, tn, to / tn, identical(ro, rn), as.numeric(object.size(ro)) / 2^20))
  }
}
## stationary, the common case
sp <- eo$inla.spde2.pcmatern(mesh, prior.range = c(0.3, 0.5), prior.sigma = c(1, 0.5))
cat("pcmatern BLC rows:", nrow(sp$param.inla$BLC), "\n")
