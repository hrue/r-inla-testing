################################################################################
#
# Per-call cost of the rgeneric callback as the inla binary runs it: the C
# side evaluates inla.rgeneric.wrapper(cmd, "<model name>", theta) in the
# global environment of an embedded R. This script reproduces that call and
# splits the time of a "Q" call into its parts.
#
################################################################################

## ----- Configuration ----------------------------------------------------------
source("helpers.R")
suppressPackageStartupMessages({
  library(INLA)

})
repo <- "/Users/haziqj/GitHub/r-inla/.claude/worktrees/r-inla-speed-audit-42a1c5/rinla/R"
e <- new.env(parent = asNamespace("INLA"))
sys.source(file.path(repo, "rgeneric.R"), envir = e)
sys.source(file.path(repo, "sm.R"), envir = e)

## The proxy that the C side writes into the embedded R
inla.rgeneric.wrapper <- function(cmd, model, theta = NULL) {
  e$inla.rgeneric.wrapper(cmd, model, theta)
}

run_one <- function(n, opt) {
  fun <- if (opt) e$inla.rgeneric.ar1.model.opt else e$inla.rgeneric.ar1.model
  rm <- e$inla.rgeneric.define(fun, n = n, optimize = opt)
  assign(".inla.rgeneric.model.idx", rm$f$rgeneric, envir = globalenv())
  th <- c(0.3, 1.2)
  def <- rm$f$rgeneric$definition
  res <- def(cmd = "Q", theta = th)
  b <- mb(
    wrapper_Q = inla.rgeneric.wrapper("Q", ".inla.rgeneric.model.idx", th),
    wrapper_lnc = inla.rgeneric.wrapper("log.norm.const", ".inla.rgeneric.model.idx", th),
    wrapper_lprior = inla.rgeneric.wrapper("log.prior", ".inla.rgeneric.model.idx", th),
    model_Q_only = def(cmd = "Q", theta = th),
    model_lnc_only = def(cmd = "log.norm.const", theta = th),
    as_sparse = if (!opt) e$inla.as.sparse(res) else res,
    times = if (n > 50000) 30L else 200L
  )
  cat(sprintf("\n--- n = %d, optimize = %s ---\n", n, opt))
  print(b)
}
for (n in c(1000L, 10000L, 100000L)) {
  run_one(n, FALSE)
  run_one(n, TRUE)
}
