################################################################################
#
# Benchmark inla.lincomb.section() (R/sections.R): repository version versus
# the same code writing to one open connection instead of re-opening the ini
# file in every cat(file = , append = TRUE). Ini text (with the random binary
# file name normalised) and the binary file are compared byte for byte.
#
################################################################################

## ----- Configuration ----------------------------------------------------------
suppressPackageStartupMessages({
  library(INLA)
  library(Matrix)
})
out_dir <- "/private/tmp/claude-501/s/600391098748/scratchpad/audit/posterior-sampling"
repo_r <- "/Users/haziqj/GitHub/r-inla/.claude/worktrees/r-inla-speed-audit-42a1c5/rinla/R"
e_old <- new.env(parent = asNamespace("INLA"))
sys.source(file.path(repo_r, "sections.R"), envir = e_old)
sys.source(file.path(out_dir, "lincomb_new.R"), envir = e_old)
e_new <- new.env(parent = asNamespace("INLA"))
sys.source(file.path(repo_r, "sections.R"), envir = e_new)

## ----- Proposed: one connection (lincomb_section_new.R) -----------------------
sys.source(file.path(out_dir, "lincomb_section_new.R"), envir = e_new)

## ----- Run --------------------------------------------------------------------
run_one <- function(fun, lc) {
  d <- tempfile()
  dir.create(d)
  ini <- file.path(d, "Model.ini")
  file.create(ini)
  tm <- system.time(fun(ini, d, list(verbose = FALSE), lc))[["elapsed"]]
  txt <- readLines(ini)
  bin_line <- grep("^filename = ", txt, value = TRUE)[1]
  bin <- file.path(d, basename(sub("^filename = \\$inladatadir/", "", trimws(bin_line))))
  txt <- sub("file[0-9a-f]+", "FILE", txt)
  list(tm = tm, txt = txt, bin = readBin(bin, "raw", file.size(bin)))
}
for (n in c(5000L, 20000L)) {
  set.seed(1)
  A_sp <- sparseMatrix(i = rep(seq_len(n), each = 10), j = sample(2000, 10 * n, TRUE),
                       x = runif(10 * n), dims = c(n, 2000))
  lc <- e_old$inla.make.lincombs("(Intercept)" = rep(1, n), spatial = A_sp)
  r_old <- run_one(e_old$inla.lincomb.section, lc)
  r_new <- run_one(e_new$inla.lincomb.section, lc)
  cat(sprintf("%6d lincombs: old %.2f s  new %.2f s  ratio %.1fx  ini identical=%s  bin identical=%s\n",
              n, r_old$tm, r_new$tm, r_old$tm / r_new$tm,
              identical(r_old$txt, r_new$txt), identical(r_old$bin, r_new$bin)))
}

## ----- Rprof of the proposed version ------------------------------------------
Rprof(file.path(out_dir, "lcsec_new.rprof"), interval = 0.005)
invisible(run_one(e_new$inla.lincomb.section, lc))
Rprof(NULL)
print(head(summaryRprof(file.path(out_dir, "lcsec_new.rprof"))$by.self, 10))
