################################################################################
#
# Baseline timing and Rprof of inla.posterior.sample(n = 1000) and
# inla.posterior.sample.eval() on the Poisson fit (compact mode, ~2e4 nodes).
#
################################################################################

## ----- Configuration ----------------------------------------------------------
suppressPackageStartupMessages(library(INLA))
inla.setOption(num.threads = "2:1")
out_dir <- "/private/tmp/claude-501/s/600391098748/scratchpad/audit/posterior-sampling"
repo_r <- "/Users/haziqj/GitHub/r-inla/.claude/worktrees/r-inla-speed-audit-42a1c5/rinla/R"
e <- new.env(parent = asNamespace("INLA"))
sys.source(file.path(repo_r, "posterior.sample.R"), envir = e)
sys.source(file.path(repo_r, "qsample.R"), envir = e)
fit <- readRDS(file.path(out_dir, "fit_pois.rds"))

## ----- Timing -----------------------------------------------------------------
set.seed(1)
print(system.time(s1 <- e$inla.posterior.sample(1000, fit, parallel.configs = FALSE)))
set.seed(1)
print(system.time(s2 <- e$inla.posterior.sample(1000, fit)))
print(system.time(s3 <- e$inla.posterior.sample(1000, fit, add.names = FALSE,
                                                parallel.configs = FALSE)))
print(object.size(s1), units = "MB")
print(object.size(s3), units = "MB")

## ----- Rprof ------------------------------------------------------------------
Rprof(file.path(out_dir, "ps.rprof"), interval = 0.005)
set.seed(1)
s1 <- e$inla.posterior.sample(1000, fit, parallel.configs = FALSE)
Rprof(NULL)
sp <- summaryRprof(file.path(out_dir, "ps.rprof"))
print(head(sp$by.total, 30))
print(head(sp$by.self, 20))

## ----- eval -------------------------------------------------------------------
fun <- function(...) c(mean(idx), Intercept, z, theta)
print(system.time(f1 <- e$inla.posterior.sample.eval(fun, s1)))
Rprof(file.path(out_dir, "pse.rprof"), interval = 0.002)
f1 <- e$inla.posterior.sample.eval(fun, s1)
Rprof(NULL)
sp <- summaryRprof(file.path(out_dir, "pse.rprof"))
print(head(sp$by.total, 20))
