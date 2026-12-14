################################################################################
#
# Attribute the inla.posterior.sample.eval() per-sample cost: JIT compile of
# the fresh closure copy versus names-carrying row subsetting.
#
################################################################################

## ----- Configuration ----------------------------------------------------------
suppressPackageStartupMessages(library(INLA))
out_dir <- "/private/tmp/claude-501/s/600391098748/scratchpad/audit/posterior-sampling"
repo_r <- "/Users/haziqj/GitHub/r-inla/.claude/worktrees/r-inla-speed-audit-42a1c5/rinla/R"
e <- new.env(parent = asNamespace("INLA"))
sys.source(file.path(repo_r, "posterior.sample.R"), envir = e)
fit <- readRDS(file.path(out_dir, "fit_pois.rds"))
samp <- e$inla.posterior.sample(1000, fit, seed = 1L)
options(mc.cores = 1)
f <- function(...) c(Intercept, z, theta)

## ----- Attribution ------------------------------------------------------------
t_base <- system.time(e$inla.posterior.sample.eval(f, samp))[["elapsed"]]
fc <- compiler::cmpfun(f)
t_cmp <- system.time(e$inla.posterior.sample.eval(fc, samp))[["elapsed"]]
lat <- samp[[1]]$latent
t_names <- system.time(for (i in 1:1000) for (k in 1:5) as.vector(lat[1:10000, 1]))[["elapsed"]]
t_vec <- system.time(for (i in 1:1000) for (k in 1:5) as.vector(lat[1:10000]))[["elapsed"]]
cat(sprintf("eval 1000 samples: as is %.3f s, fun pre-compiled %.3f s\n", t_base, t_cmp))
cat(sprintf("5000 subsets of 10000 rows: lat[idx, 1] %.3f s, lat[idx] %.3f s\n", t_names, t_vec))
