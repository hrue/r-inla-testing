## Benchmark: per-configuration sparseMatrix() (3 per config in config_preopt,
## 2 in config) versus building the CSC pattern once and only permuting x
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/collect-results/common.R")
## upper-triangular pattern of a sparse symmetric precision (0-based, as in configs.dat)
make_pattern <- function(n, extra_per_col) {
  set.seed(n)
  i <- c(0:(n - 1), unlist(lapply(0:(n - 1), function(j) if (j > 0) sample(0:(j - 1), min(j, extra_per_col)) else integer(0))))
  j <- c(0:(n - 1), unlist(lapply(0:(n - 1), function(j) rep(j, min(j, extra_per_col)))))
  o <- sample(length(i))  # C order is not CSC order
  list(i = as.integer(i[o]), j = as.integer(j[o]))
}
old_build <- function(ci, cj, x, n) {
  sparseMatrix(i = c(ci, c()), j = c(cj, c()), x = c(x, c()), dims = c(n, n), index1 = FALSE, repr = "C")
}
## proposed: once per file
make_template <- function(ci, cj, n) {
  P <- sparseMatrix(i = ci, j = cj, x = as.double(seq_along(ci)), dims = c(n, n), index1 = FALSE, repr = "C")
  perm <- as.integer(P@x)
  ## fall back to sparseMatrix() if (i, j) has duplicates (they would be summed)
  if (length(perm) != length(ci)) return(NULL)
  list(P = P, perm = perm)
}
new_build <- function(tmpl, x) { Q <- tmpl$P; Q@x <- x[tmpl$perm]; Q }

for (cfg in list(c(n = 5313, k = 30, nconfig = 15), c(n = 2e4, k = 10, nconfig = 30), c(n = 1e5, k = 10, nconfig = 30))) {
  n <- cfg[["n"]]; pat <- make_pattern(n, cfg[["k"]]); nz <- length(pat$i); nconf <- cfg[["nconfig"]]
  xs <- lapply(seq_len(3), function(r) { x <- rnorm(nz); x[sample(nz, 10)] <- 0; x })  # include explicit zeros
  tmpl <- make_template(pat$i, pat$j, n)
  for (r in 1:3) stopifnot(identical(old_build(pat$i, pat$j, xs[[r]], n), new_build(tmpl, xs[[r]])))
  ## loop over configurations: 3 matrices (Q, Qinv, Qprior) per config as in config_preopt
  old <- tm(for (k in seq_len(nconf)) for (r in 1:3) old_build(pat$i, pat$j, xs[[r]], n), 3)
  new <- tm({tmpl <- make_template(pat$i, pat$j, n); for (k in seq_len(nconf)) for (r in 1:3) new_build(tmpl, xs[[r]])}, 3)
  fmt(sprintf("n=%d nz=%d nconfig=%d", n, nz, nconf), old, new)
}
