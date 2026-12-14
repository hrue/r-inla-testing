################################################################################
#
# Extra identical() checks of ps_new.R against the repository version: with
# a selection, with intern = TRUE, and with skew.corr = FALSE.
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
sys.source(file.path(repo_r, "posterior.sample.R"), envir = e_new)
sys.source(file.path(out_dir, "ps_new.R"), envir = e_new)

## ----- Checks -----------------------------------------------------------------
chk <- function(label, fit, ...) {
  set.seed(3)
  a <- suppressWarnings(e_old$inla.posterior.sample(100, fit, seed = 99L, ...))
  set.seed(3)
  b <- suppressWarnings(e_new$inla.posterior.sample(100, fit, seed = 99L, ...))
  cat(sprintf("%-40s identical=%s\n", label, identical(a, b)))
}
for (ff in c("fit_pois.rds", "fit_pois_classic.rds")) {
  fit <- readRDS(file.path(out_dir, ff))
  chk(paste(ff, "selection"), fit, selection = list(idx = 1:50, "(Intercept)" = 1, Predictor = c(3, 7)))
  chk(paste(ff, "intern"), fit, intern = TRUE)
  chk(paste(ff, "skew.corr=FALSE"), fit, skew.corr = FALSE)
  chk(paste(ff, "selection add.names=FALSE"), fit, selection = list(tt = 0), add.names = FALSE)
}
