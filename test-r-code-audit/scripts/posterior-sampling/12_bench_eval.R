################################################################################
#
# Benchmark inla.posterior.sample.eval(): repository version versus
# eval_new.R on 1000 samples from the compact Poisson fit (19202 values per
# sample), serial (mc.cores = 1) and with the default 2 forked workers.
#
################################################################################

## ----- Configuration ----------------------------------------------------------
suppressPackageStartupMessages(library(INLA))
inla.setOption(num.threads = "2:1")
out_dir <- "/private/tmp/claude-501/s/600391098748/scratchpad/audit/posterior-sampling"
repo_r <- "/Users/haziqj/GitHub/r-inla/.claude/worktrees/r-inla-speed-audit-42a1c5/rinla/R"
e_old <- new.env(parent = asNamespace("INLA"))
sys.source(file.path(repo_r, "posterior.sample.R"), envir = e_old)
e_new <- new.env(parent = asNamespace("INLA"))
sys.source(file.path(out_dir, "eval_new.R"), envir = e_new)
fit <- readRDS(file.path(out_dir, "fit_pois.rds"))
set.seed(1)
samp <- e_old$inla.posterior.sample(1000, fit, seed = 1L)
cat("JIT level:", compiler::enableJIT(-1L), "\n")

## ----- Functions to evaluate --------------------------------------------------
funs <- list(
  small = function(...) c(Intercept, z, theta),
  medium = function(...) {
    eta <- Intercept + z * 0.5 + idx[1:100]
    lam <- exp(eta)
    c(mean = mean(lam), sd = sd(lam), q = quantile(lam, c(0.1, 0.9)))
  },
  predictor = function(...) exp(Predictor[1:500]),
  names = c("Intercept", "z")
)

## ----- Benchmarks -------------------------------------------------------------
for (cores in c(1L, 2L)) {
  options(mc.cores = cores)
  for (nm in names(funs)) {
    t_old <- system.time(r_old <- e_old$inla.posterior.sample.eval(funs[[nm]], samp))[["elapsed"]]
    t_new <- system.time(r_new <- e_new$inla.posterior.sample.eval(funs[[nm]], samp))[["elapsed"]]
    cat(sprintf("mc.cores=%d %-9s old %.3f s  new %.3f s  ratio %4.1fx  identical=%s\n",
                cores, nm, t_old, t_new, t_old / t_new, identical(r_old, r_new)))
  }
}
