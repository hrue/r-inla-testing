################################################################################
#
# Rprof of the proposed inla.posterior.sample() (ps_new.R) on the compact fit,
# to see what R-side cost remains after the changes.
#
################################################################################

## ----- Configuration ----------------------------------------------------------
suppressPackageStartupMessages(library(INLA))
inla.setOption(num.threads = "2:1")
out_dir <- "/private/tmp/claude-501/s/600391098748/scratchpad/audit/posterior-sampling"
repo_r <- "/Users/haziqj/GitHub/r-inla/.claude/worktrees/r-inla-speed-audit-42a1c5/rinla/R"
e_new <- new.env(parent = asNamespace("INLA"))
sys.source(file.path(repo_r, "posterior.sample.R"), envir = e_new)
sys.source(file.path(out_dir, "ps_new.R"), envir = e_new)
fit <- readRDS(file.path(out_dir, "fit_pois.rds"))

## ----- Rprof ------------------------------------------------------------------
Rprof(file.path(out_dir, "ps_new2.rprof"), interval = 0.005)
invisible(e_new$inla.posterior.sample(1000, fit, seed = 1L))
Rprof(NULL)
sp <- summaryRprof(file.path(out_dir, "ps_new2.rprof"))
print(sp$sampling.time)
print(head(sp$by.self, 15))
