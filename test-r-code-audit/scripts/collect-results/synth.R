## Synthetic files in the exact on-disk layout written by the inla program
synth_dir <- file.path("/private/tmp/claude-501/s/600391098748/scratchpad/audit/collect-results", "synth")
dir.create(synth_dir, showWarnings = FALSE)
## marginal-densities.dat: per record [index(0-based), np, x1, y1, ..., xnp, ynp]
make_marg_file <- function(m, np = 43L, file = file.path(synth_dir, sprintf("marg_%d_%d.dat", m, np)),
                           nan_frac = 0, variable = FALSE) {
  if (file.exists(file)) return(file)
  fp <- file(file, "wb")
  chunk <- 20000L
  done <- 0L
  set.seed(m)
  while (done < m) {
    k <- min(chunk, m - done)
    if (variable) {
      nps <- sample(c(np, np + 32L), k, TRUE)
    } else nps <- rep(np, k)
    recs <- lapply(seq_len(k), function(r) {
      x <- sort(rnorm(nps[r])); y <- dnorm(x)
      if (nan_frac > 0 && runif(1) < nan_frac) y[1] <- NaN
      c(done + r - 1, nps[r], as.vector(rbind(x, y)))
    })
    writeBin(unlist(recs), fp)
    done <- done + k
  }
  close(fp)
  file
}
## quantiles.dat / cdf.dat: per record [index, np, p1, q1, ..., pnp, qnp]; mode.dat: np = 1, p = NaN
make_quant_file <- function(m, np = 3L, mode = FALSE,
                            file = file.path(synth_dir, sprintf("%s_%d.dat", if (mode) "mode" else "quant", m))) {
  if (file.exists(file)) return(file)
  set.seed(m + 1)
  p <- if (mode) NaN else c(0.025, 0.5, 0.975)[seq_len(np)]
  q <- matrix(rnorm(m * np), np, m)
  M <- rbind(0:(m - 1), np, matrix(rbind(rep(p, m), as.vector(q)), 2 * np, m))
  writeBin(as.vector(M), file)
  file
}
## summary.dat: [index, mean, sd] per record. symmetric-kld.dat: [index, kld]
make_summary_file <- function(m, file = file.path(synth_dir, sprintf("summary_%d.dat", m))) {
  if (file.exists(file)) return(file)
  writeBin(as.vector(rbind(0:(m - 1), rnorm(m), runif(m))), file); file
}
make_kld_file <- function(m, file = file.path(synth_dir, sprintf("kld_%d.dat", m))) {
  if (file.exists(file)) return(file)
  writeBin(as.vector(rbind(0:(m - 1), runif(m) * 1e-10)), file); file
}
## a results directory with predictor/ and predictor-user-scale/ for m marginals
make_pred_dir <- function(m, np = 43L) {
  d <- file.path(synth_dir, sprintf("res_%d", m))
  for (sd in c("predictor", "predictor-user-scale")) {
    p <- file.path(d, sd); dir.create(p, recursive = TRUE, showWarnings = FALSE)
    writeLines(as.character(m), file.path(p, "N")); writeLines(sd, file.path(p, "TAG"))
    writeBin(c(m, m, m, 1, 1), file.path(p, "size.dat"))
    for (f in c("summary.dat", "quantiles.dat", "mode.dat", "symmetric-kld.dat", "marginal-densities.dat")) {
      dst <- file.path(p, f)
      if (!file.exists(dst)) {
        src <- switch(f, summary.dat = make_summary_file(m), quantiles.dat = make_quant_file(m),
                      mode.dat = make_quant_file(m, np = 1L, mode = TRUE), `symmetric-kld.dat` = make_kld_file(m),
                      `marginal-densities.dat` = make_marg_file(m, np))
        file.symlink(src, dst)
      }
    }
  }
  d
}
