## Benchmark inla.collect.random on a synthetic large f() term (e.g. space-time
## or iid over many levels): repository vs patched (fixed reader, vectorised
## marginal list with dimnames set at creation)
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/collect-results/common.R")
source(file.path(scratch, "synth.R"))
e <- load_repo_c(); p <- load_new_c()
make_random_dir <- function(m) {
  d <- file.path(synth_dir, sprintf("rand_%d", m)); r <- file.path(d, "random.effect0000000001")
  dir.create(r, recursive = TRUE, showWarnings = FALSE)
  writeLines("st", file.path(r, "TAG")); writeLines("iid", file.path(r, "MODEL")); writeLines(as.character(m), file.path(r, "N"))
  writeBin(c(m, m, m, 1, 1), file.path(r, "size.dat"))
  ## summary.dat for random effects holds [ID, mean, sd]
  for (f in c("summary.dat", "quantiles.dat", "mode.dat", "symmetric-kld.dat", "marginal-densities.dat")) {
    dst <- file.path(r, f)
    if (!file.exists(dst)) file.symlink(switch(f, summary.dat = make_summary_file(m), quantiles.dat = make_quant_file(m),
      mode.dat = make_quant_file(m, np = 1L, mode = TRUE), `symmetric-kld.dat` = make_kld_file(m),
      `marginal-densities.dat` = make_marg_file(m)), dst)
  }
  d
}
for (m in c(1e4L, 1e5L, 3e5L)) {
  d <- make_random_dir(m)
  a <- e$inla.collect.random(d); b <- p$inla.collect.random(d); stopifnot(identical(a, b)); rm(a, b)
  fmt(sprintf("collect.random m=%d", m), tm(e$inla.collect.random(d), 3), tm(p$inla.collect.random(d), 3))
}
