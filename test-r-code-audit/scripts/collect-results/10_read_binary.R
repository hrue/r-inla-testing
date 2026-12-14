## Benchmark: inla.read.binary.file (n = file size in bytes) vs n = size %/% 8
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/collect-results/common.R")
source(file.path(scratch, "synth.R"))
e <- load_repo()
read_new <- function(file, silent = TRUE) {
  if (file.exists(file)) {
    len <- file.info(file)$size
    fp <- file(file, "rb")
    on.exit(close(fp))
    xx <- readBin(fp, numeric(), n = len %/% 8)
    if (anyNA(xx)) xx[is.nan(xx)] <- NA
  } else {
    if (!silent) warning(paste("File does not exits: ", file))
    xx <- NULL
  }
  xx
}
for (m in c(1e4, 1e5, 3e5)) {
  f <- make_marg_file(as.integer(m), nan_frac = 0)
  fz <- file.info(f)$size
  stopifnot(identical(e$inla.read.binary.file(f), read_new(f)))
  old <- tm(e$inla.read.binary.file(f))
  new <- tm(read_new(f))
  fmt(sprintf("m=%d (%.0f MB file)", as.integer(m), fz / 2^20), old, new)
}
f2 <- make_marg_file(10000L, nan_frac = 0.05, file = file.path(synth_dir, "marg_nan.dat"))
a <- e$inla.read.binary.file(f2); b <- read_new(f2)
stopifnot(identical(a, b), sum(is.na(a)) > 0, !any(is.nan(a)))
cat("NaN case identical: TRUE\n")
