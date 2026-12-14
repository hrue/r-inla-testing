################################################################################
#
# Per-call cost and Rprof of the marginal toolbox (repository marginal.R) on
# real 43-point marginals from the Poisson fit.
#
################################################################################

## ----- Configuration ----------------------------------------------------------
suppressPackageStartupMessages(library(INLA))
out_dir <- "/private/tmp/claude-501/s/600391098748/scratchpad/audit/posterior-sampling"
repo_r <- "/Users/haziqj/GitHub/r-inla/.claude/worktrees/r-inla-speed-audit-42a1c5/rinla/R"
e <- new.env(parent = asNamespace("INLA"))
sys.source(file.path(repo_r, "marginal.R"), envir = e)
fit <- readRDS(file.path(out_dir, "fit_pois.rds"))
marg <- fit$marginals.random$idx[1:200]

## ----- Per-call times (ms) ----------------------------------------------------
per_call <- function(f) {
  1000 * system.time(for (m in marg) f(m))[["elapsed"]] / length(marg)
}
res <- c(
  smarginal = per_call(function(m) e$inla.smarginal(m)),
  emarginal = per_call(function(m) e$inla.emarginal(function(x) x, m)),
  qmarginal = per_call(function(m) e$inla.qmarginal(c(0.025, 0.5, 0.975), m)),
  pmarginal = per_call(function(m) e$inla.pmarginal(0, m)),
  dmarginal_100 = per_call(function(m) e$inla.dmarginal(seq(-1, 1, length.out = 100), m)),
  zmarginal = per_call(function(m) e$inla.zmarginal(m, silent = TRUE)),
  hpdmarginal = per_call(function(m) e$inla.hpdmarginal(0.95, m)),
  tmarginal_exp = per_call(function(m) e$inla.tmarginal(function(x) exp(x), m)),
  mmarginal = per_call(function(m) e$inla.mmarginal(m))
)
print(round(res, 2))

## ----- Rprof: tmarginal, zmarginal, mmarginal ---------------------------------
prof <- function(label, f) {
  pf <- file.path(out_dir, paste0("marg_", label, ".rprof"))
  Rprof(pf, interval = 0.002)
  for (m in marg[1:100]) f(m)
  Rprof(NULL)
  sp <- summaryRprof(pf)
  cat("\n=====", label, "=====\n")
  print(head(sp$by.total, 18))
}
prof("tmarginal", function(m) e$inla.tmarginal(function(x) exp(x), m))
prof("zmarginal", function(m) e$inla.zmarginal(m, silent = TRUE))
prof("mmarginal", function(m) e$inla.mmarginal(m))
