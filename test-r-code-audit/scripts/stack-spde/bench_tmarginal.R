suppressPackageStartupMessages(library(INLA))
repo <- "/Users/haziqj/GitHub/r-inla/.claude/worktrees/r-inla-speed-audit-42a1c5/rinla/R"
e <- new.env(parent = asNamespace("INLA")); sys.source(file.path(repo, "marginal.R"), envir = e)
e2 <- new.env(parent = asNamespace("INLA")); sys.source(file.path(repo, "marginal.R"), envir = e2)
## Proposed: vectorised spline evaluation in inla.dmarginal (same values)
e2$inla.dmarginal <- function(x, marginal, log = FALSE) {
  f <- inla.sfmarginal(inla.smarginal(marginal))
  inside <- x >= f[["range"]][[1L]] & x <= f[["range"]][[2L]]
  d <- rep(if (log) -Inf else 0.0, length(x))
  if (any(inside)) {
    v <- f[["fun"]](x[inside])
    d[inside] <- if (log) v else exp(v)
  }
  d
}
environment(e2$inla.dmarginal) <- e2
xg <- seq(-3, 3, length.out = 75); m <- cbind(x = xg, y = dnorm(xg))
ok <- identical(e$inla.tmarginal(function(y) exp(y), m), e2$inla.tmarginal(function(y) exp(y), m))
t_old <- system.time(for (i in 1:300) e$inla.tmarginal(function(y) exp(y), m))[3] / 300
t_new <- system.time(for (i in 1:300) e2$inla.tmarginal(function(y) exp(y), m))[3] / 300
cat(sprintf("inla.tmarginal per marginal: old %.2f ms new %.2f ms ratio %.1fx identical=%s\n", 1000 * t_old, 1000 * t_new, t_old / t_new, ok))
