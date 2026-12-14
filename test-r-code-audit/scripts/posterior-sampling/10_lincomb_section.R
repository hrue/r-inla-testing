################################################################################
#
# Side measurement: cost of writing lincombs in inla.lincomb.section()
# (R/sections.R) for 5000 and 20000 lincombs built by inla.make.lincombs().
#
################################################################################

## ----- Configuration ----------------------------------------------------------
suppressPackageStartupMessages({
  library(INLA)
  library(Matrix)
})
out_dir <- "/private/tmp/claude-501/s/600391098748/scratchpad/audit/posterior-sampling"
repo_r <- "/Users/haziqj/GitHub/r-inla/.claude/worktrees/r-inla-speed-audit-42a1c5/rinla/R"
e <- new.env(parent = asNamespace("INLA"))
sys.source(file.path(repo_r, "sections.R"), envir = e)
sys.source(file.path(out_dir, "lincomb_new.R"), envir = e)

## ----- Timing -----------------------------------------------------------------
for (n in c(5000L, 20000L)) {
  set.seed(1)
  A_sp <- sparseMatrix(i = rep(seq_len(n), each = 10), j = sample(2000, 10 * n, TRUE),
                       x = runif(10 * n), dims = c(n, 2000))
  lc <- e$inla.make.lincombs("(Intercept)" = rep(1, n), spatial = A_sp)
  d <- tempfile()
  dir.create(d)
  ini <- file.path(d, "Model.ini")
  file.create(ini)
  tm <- system.time(e$inla.lincomb.section(ini, d, list(verbose = FALSE), lc))[["elapsed"]]
  cat(sprintf("inla.lincomb.section: %d lincombs %.2f s\n", n, tm))
  Rprof(file.path(out_dir, "lcsec.rprof"), interval = 0.005)
  e$inla.lincomb.section(ini, d, list(verbose = FALSE), lc)
  Rprof(NULL)
  print(head(summaryRprof(file.path(out_dir, "lcsec.rprof"))$by.self, 8))
}
