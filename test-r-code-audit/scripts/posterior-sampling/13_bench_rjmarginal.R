################################################################################
#
# Benchmark inla.rjmarginal() (joint sampling of a selection, always with the
# skew-normal correction) with the repository inla.posterior.sample() versus
# ps_new.R (vectorised speed.fsn). Seeded so outputs can be compared.
#
################################################################################

## ----- Configuration ----------------------------------------------------------
suppressPackageStartupMessages(library(INLA))
inla.setOption(num.threads = "2:1")
out_dir <- "/private/tmp/claude-501/s/600391098748/scratchpad/audit/posterior-sampling"
repo_r <- "/Users/haziqj/GitHub/r-inla/.claude/worktrees/r-inla-speed-audit-42a1c5/rinla/R"
e_old <- new.env(parent = asNamespace("INLA"))
sys.source(file.path(repo_r, "posterior.sample.R"), envir = e_old)
sys.source(file.path(repo_r, "jmarginal.R"), envir = e_old)
e_new <- new.env(parent = asNamespace("INLA"))
sys.source(file.path(repo_r, "posterior.sample.R"), envir = e_new)
sys.source(file.path(out_dir, "ps_new.R"), envir = e_new)
sys.source(file.path(repo_r, "jmarginal.R"), envir = e_new)
e_old$inla.create.sn.cache()

## ----- Fit with a 60-node selection -------------------------------------------
set.seed(1)
n <- 600
idx <- rep(1:60, each = 10)
u <- rnorm(60)
y <- rpois(n, exp(-1 + u[idx]))
fit <- inla(y ~ 1 + f(idx, model = "iid"), family = "poisson",
            data = data.frame(y, idx), selection = list(idx = 1:60))
cat("selection size:", length(fit$selection$names), " skewness range:",
    format(range(fit$selection$skewness), digits = 3), "\n")

## ----- Benchmark --------------------------------------------------------------
for (ns in c(1000L, 10000L)) {
  set.seed(7)
  t_old <- system.time(r_old <- e_old$inla.rjmarginal(ns, fit))[["elapsed"]]
  set.seed(7)
  t_new <- system.time(r_new <- e_new$inla.rjmarginal(ns, fit))[["elapsed"]]
  ## qsample draws with seed = 0, so compare the deterministic map on the same
  ## Gaussian draws instead: re-run both with a fixed GMRFLib seed
  cat(sprintf("rjmarginal n=%5d: old %.2f s  new %.2f s  ratio %.1fx\n",
              ns, t_old, t_new, t_old / t_new))
}
