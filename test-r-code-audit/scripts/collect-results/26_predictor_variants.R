## identical() checks of the proposed inla.collect.predictor on layout variants:
## A-matrix case (nrep = 2), cdf.dat present, mode.dat absent, no user-scale dir
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/collect-results/common.R")
source(file.path(scratch, "synth.R"))
e <- load_repo_c(); p <- load_new_c()
mk <- function(name, nA, n, with_mode = TRUE, with_cdf = FALSE, user = TRUE) {
  d <- file.path(synth_dir, name); unlink(d, recursive = TRUE); m <- nA + n
  for (sd in c("predictor", if (user) "predictor-user-scale")) {
    pth <- file.path(d, sd); dir.create(pth, recursive = TRUE)
    writeLines(as.character(m), file.path(pth, "N")); writeLines(sd, file.path(pth, "TAG"))
    writeBin(c(n, m, m, 1, if (nA > 0) 2 else 1), file.path(pth, "size.dat"))
    file.copy(make_summary_file(m), file.path(pth, "summary.dat"))
    file.copy(make_quant_file(m), file.path(pth, "quantiles.dat"))
    if (with_mode) file.copy(make_quant_file(m, np = 1L, mode = TRUE), file.path(pth, "mode.dat"))
    if (with_cdf) file.copy(make_quant_file(m, np = 2L, file = file.path(synth_dir, sprintf("cdf_%d.dat", m))), file.path(pth, "cdf.dat"))
    file.copy(make_kld_file(m), file.path(pth, "symmetric-kld.dat"))
    file.copy(make_marg_file(m, variable = TRUE, file = file.path(synth_dir, sprintf("margv_%d.dat", m))), file.path(pth, "marginal-densities.dat"))
  }
  d
}
for (cfg in list(list("pA", 300, 1200), list("pA_cdf_nomode", 50, 950, FALSE, TRUE), list("p_nouser", 0, 1000, TRUE, FALSE, FALSE))) {
  d <- do.call(mk, cfg)
  a <- e$inla.collect.predictor(d); b <- p$inla.collect.predictor(d)
  cat(sprintf("%-15s identical: %s  (rows %d, cols: %s)\n", cfg[[1]], identical(a, b), nrow(a$summary.linear.predictor),
              paste(names(a$summary.linear.predictor), collapse = ",")))
}
