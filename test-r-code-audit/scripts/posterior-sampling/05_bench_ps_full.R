################################################################################
#
# End-to-end benchmark of inla.posterior.sample(): repository version versus
# ps_new.R. Uses seed != 0 (serial, reproducible GMRFLib stream) so outputs can
# be compared with identical(). Usage: Rscript 05_bench_ps_full.R <fit> <n>
#
################################################################################

## ----- Configuration ----------------------------------------------------------
suppressPackageStartupMessages(library(INLA))
inla.setOption(num.threads = "2:1")
out_dir <- "/private/tmp/claude-501/s/600391098748/scratchpad/audit/posterior-sampling"
repo_r <- "/Users/haziqj/GitHub/r-inla/.claude/worktrees/r-inla-speed-audit-42a1c5/rinla/R"
args <- commandArgs(TRUE)
fit_file <- if (length(args) >= 1) args[1] else "fit_pois.rds"
n_samp <- if (length(args) >= 2) as.integer(args[2]) else 1000L
e_old <- new.env(parent = asNamespace("INLA"))
sys.source(file.path(repo_r, "posterior.sample.R"), envir = e_old)
e_new <- new.env(parent = asNamespace("INLA"))
sys.source(file.path(repo_r, "posterior.sample.R"), envir = e_new)
sys.source(file.path(out_dir, "ps_new.R"), envir = e_new)
fit <- readRDS(file.path(out_dir, fit_file))
e_old$inla.create.sn.cache()

mem_of <- function(expr) {
  gc(reset = TRUE)
  g0 <- sum(gc()[, 2])
  val <- expr
  g1 <- sum(gc()[, 2])
  list(val = val, mb = g1 - g0)
}

## ----- Run both, same seeds ---------------------------------------------------
for (an in c(TRUE, FALSE)) {
  set.seed(42)
  t_old <- system.time(m_old <- mem_of(e_old$inla.posterior.sample(
    n_samp, fit, seed = 123L, add.names = an)))[["elapsed"]]
  set.seed(42)
  t_new <- system.time(m_new <- mem_of(e_new$inla.posterior.sample(
    n_samp, fit, seed = 123L, add.names = an)))[["elapsed"]]
  cat(sprintf("%s n=%d add.names=%s: old %.2f s (%.0f MB), new %.2f s (%.0f MB), ratio %.2fx, identical=%s\n",
              fit_file, n_samp, an, t_old, m_old$mb, t_new, m_new$mb, t_old / t_new,
              identical(m_old$val, m_new$val)))
  if (!identical(m_old$val, m_new$val)) print(all.equal(m_old$val, m_new$val))
  rm(m_old, m_new)
}

## ----- R-side time only (Rprof CPU, child process excluded) -------------------
for (nm in c("old", "new")) {
  ee <- if (nm == "old") e_old else e_new
  pf <- file.path(out_dir, paste0("ps_", nm, ".rprof"))
  set.seed(42)
  Rprof(pf, interval = 0.005)
  invisible(ee$inla.posterior.sample(n_samp, fit, seed = 123L))
  Rprof(NULL)
  sp <- summaryRprof(pf)
  qs <- if ("inla.qsample" %in% rownames(sp$by.total)) sp$by.total["inla.qsample", "total.time"] else 0
  cat(sprintf("%s: R CPU total %.2f s, of which inla.qsample (R side) %.2f s\n",
              nm, sp$sampling.time, qs))
}
