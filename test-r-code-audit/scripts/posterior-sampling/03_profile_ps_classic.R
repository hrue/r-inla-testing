################################################################################
#
# Timing and Rprof of inla.posterior.sample() on the classic-mode Poisson fit
# (19202 latent nodes, non-zero skewness, skew-normal correction active).
#
################################################################################

## ----- Configuration ----------------------------------------------------------
suppressPackageStartupMessages(library(INLA))
inla.setOption(num.threads = "2:1")
out_dir <- "/private/tmp/claude-501/s/600391098748/scratchpad/audit/posterior-sampling"
repo_r <- "/Users/haziqj/GitHub/r-inla/.claude/worktrees/r-inla-speed-audit-42a1c5/rinla/R"
e <- new.env(parent = asNamespace("INLA"))
sys.source(file.path(repo_r, "posterior.sample.R"), envir = e)
fit <- readRDS(file.path(out_dir, "fit_pois_classic.rds"))
n_samp <- as.integer(commandArgs(TRUE)[1])
if (is.na(n_samp)) n_samp <- 100L

## ----- sn.cache build cost ----------------------------------------------------
print(system.time(e$inla.create.sn.cache()))

## ----- Timing -----------------------------------------------------------------
set.seed(1)
print(system.time(s0 <- e$inla.posterior.sample(n_samp, fit, parallel.configs = FALSE,
                                                skew.corr = FALSE)))
set.seed(1)
print(system.time(s1 <- e$inla.posterior.sample(n_samp, fit, parallel.configs = FALSE)))

## ----- Rprof ------------------------------------------------------------------
Rprof(file.path(out_dir, "psc.rprof"), interval = 0.01)
set.seed(1)
s1 <- e$inla.posterior.sample(n_samp, fit, parallel.configs = FALSE)
Rprof(NULL)
sp <- summaryRprof(file.path(out_dir, "psc.rprof"))
print(head(sp$by.total, 25))
print(head(sp$by.self, 15))
