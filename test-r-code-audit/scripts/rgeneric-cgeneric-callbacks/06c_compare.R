## Compare numerical result files (.dat) between two model directories
args <- commandArgs(trailingOnly = TRUE)
d0 <- file.path(args[1], "inla.model", "results.files-0000000001")
d1 <- file.path(args[2], "inla.model", "results.files-0000000001")
f <- list.files(d0, recursive = TRUE)
f <- f[grepl("\\.dat$", f)]
mx <- 0
nd <- 0
for (x in f) {
  a <- readBin(file.path(d0, x), "double", 1e7)
  b <- readBin(file.path(d1, x), "double", 1e7)
  if (!length(a) && !length(b)) next
  if (length(a) != length(b)) { cat("length differs:", x, "\n"); nd <- nd + 1; next }
  ok <- !(is.na(a) & is.na(b))
  d <- if (any(ok)) max(abs(a[ok] - b[ok]) / pmax(1, abs(a[ok])), na.rm = TRUE) else 0
  if (d > 0) nd <- nd + 1
  mx <- max(mx, d)
}
cat(sprintf("%s vs %s: %d .dat files, %d differ, max relative difference %.3e\n", args[1], args[2], length(f), nd, mx))
