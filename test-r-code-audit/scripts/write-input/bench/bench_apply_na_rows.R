## Benchmark: per-row apply() NA checks in inla.create.data.file() for the
## multi-column families (agaussian, cenpoisson2, cennbinomial2, gaussianjw, fl,
## rcpoisson, tpoisson, gammacountmean, occupancy, cloglike, bgev, nmix...).
## e.g. create.data.file.R:452, 463, 472, 483-488, 517, 556, 576, 711, 729, 758.
## Proposed: rowSums(is.na(.)) / is.na(.[[k]]) on the data.frame columns.
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/write-input/common.R")
for (n in c(1e5, 1e6)) {
  set.seed(1)
  M <- matrix(rnorm(5 * n), n, 5, dimnames = list(NULL, paste0("Y", 1:5)))
  M[sample(5 * n, n)] <- NA
  M[sample(n, n / 10), ] <- NA
  Y <- as.data.frame(M)
  response <- cbind(IDX = seq(0L, n - 1L), Y)
  col.y <- 2:6
  t0 <- system.time(a <- apply(response[, col.y, drop = FALSE], 1, function(x) all(is.na(x))))[["elapsed"]]
  t1 <- system.time(b <- rowSums(!is.na(response[, col.y, drop = FALSE])) == 0L)[["elapsed"]]
  stopifnot(identical(unname(a), unname(b)))
  ## single column variant (rcpoisson/tpoisson/gammacountmean): apply(response[, 2, drop = FALSE], 1, anyNA)
  t2 <- system.time(c0 <- apply(response[, 2, drop = FALSE], 1, function(x) anyNA(x)))[["elapsed"]]
  t3 <- system.time(c1 <- is.na(response[[2]]))[["elapsed"]]
  stopifnot(identical(unname(c0), c1))
  cat(sprintf("n=%.0e: all-NA rows over 5 cols: apply %.3f s vs rowSums %.3f s (x%.0f); 1-col anyNA: apply %.3f s vs is.na %.4f s (x%.0f)\n",
              n, t0, t1, t0 / t1, t2, t3, t2 / max(t3, 1e-4)))
}
