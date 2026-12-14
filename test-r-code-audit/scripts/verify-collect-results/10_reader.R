################################################################################
#
# Finding read-binary-overallocation: old vs proposed inla.read.binary.file
#
################################################################################

## ----- Configuration ----------------------------------------------------------
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/verify-collect-results/common.R")
e <- load_repo()
old_read <- e$inla.read.binary.file
new_read <- compiler::cmpfun(function(file, silent = TRUE) {
  if (file.exists(file)) {
    len <- file.info(file)$size
    fp <- file(file, "rb")
    on.exit(close(fp))
    xx <- readBin(fp, numeric(), n = len %/% 8)
    if (anyNA(xx)) {
      xx[is.nan(xx)] <- NA
    }
  } else {
    if (!silent) warning(paste("File does not exits: ", file))
    xx <- NULL
  }
  return(xx)
})
tmp <- file.path(vdir, "tmp_reader")
dir.create(tmp, showWarnings = FALSE)

## ----- Correctness on edge cases ----------------------------------------------
wr <- function(x, f, extra = raw(0)) {
  con <- file(f, "wb"); writeBin(x, con); if (length(extra)) writeBin(extra, con); close(con); f
}
cases <- list(
  empty = wr(numeric(0), file.path(tmp, "empty.dat")),
  one = wr(3.5, file.path(tmp, "one.dat")),
  nan = wr(c(1, NaN, NA, Inf, -Inf, NaN, 0), file.path(tmp, "nan.dat")),
  trailing = wr(c(1, 2, 3), file.path(tmp, "trail.dat"), extra = as.raw(1:5)),
  only_trailing = wr(numeric(0), file.path(tmp, "trail2.dat"), extra = as.raw(1:7))
)
for (nm in names(cases)) {
  a <- old_read(cases[[nm]]); b <- new_read(cases[[nm]])
  cat(sprintf("%-14s identical=%s len=%d anyNaN(new)=%s\n", nm, identical(a, b), length(b), any(is.nan(b))))
}
cat("missing file identical:", identical(old_read(file.path(tmp, "nope")), new_read(file.path(tmp, "nope"))), "\n")
## NA payload bits: is the NA from file kept bit-identical?
a <- old_read(cases$nan); b <- new_read(cases$nan)
cat("NA vs NaN pattern:", identical(is.na(a), is.na(b)), identical(is.nan(a), is.nan(b)), "\n")

## ----- Real files from the fits -----------------------------------------------
files <- c(
  rand1e4 = file.path(rdB, "random.effect0000000001/marginal-densities.dat"),
  pred1e5 = file.path(rdB, "predictor/marginal-densities.dat"),
  quant1e5 = file.path(rdB, "predictor/quantiles.dat"),
  summ1e5 = file.path(rdB, "predictor/summary.dat")
)
for (nm in names(files)) {
  f <- files[[nm]]
  stopifnot(identical(old_read(f), new_read(f)))
  t_old <- med(old_read(f), 7); t_new <- med(new_read(f), 7)
  p_old <- peak(old_read(f)); p_new <- peak(new_read(f))
  cat(sprintf("%-9s %6.1f MB  old %.4f s (peak %6.0f MB)  new %.4f s (peak %5.0f MB)  ratio %.1fx\n",
    nm, file.size(f) / 2^20, t_old, p_old, t_new, p_new, t_old / t_new))
}

## ----- Synthetic large file (3e5 marginals, 43 points) ------------------------
m <- 3e5
big <- file.path(tmp, "big.dat")
x <- rep(c(0, 43, rep(0.5, 86)), m)
x[sample.int(length(x), 1000)] <- NaN
wr(x, big); rm(x)
stopifnot(identical(old_read(big), new_read(big)))
t_old <- med(old_read(big), 5); t_new <- med(new_read(big), 5)
p_old <- peak(old_read(big)); p_new <- peak(new_read(big))
cat(sprintf("synth3e5 %6.1f MB  old %.4f s (peak %6.0f MB)  new %.4f s (peak %5.0f MB)  ratio %.1fx\n",
  file.size(big) / 2^20, t_old, p_old, t_new, p_new, t_old / t_new))

## Decompose: overallocation vs is.nan scan
f <- files[["pred1e5"]]; len <- file.size(f)
rb <- function(n) { fp <- file(f, "rb"); on.exit(close(fp)); readBin(fp, numeric(), n = n) }
cat(sprintf("readBin n=bytes %.4f | n=bytes/8 %.4f | is.nan subassign %.4f | anyNA %.4f\n",
  med(rb(len), 7), med(rb(len %/% 8), 7), {xx <- rb(len %/% 8); med({y <- xx; y[is.nan(y)] <- NA; y}, 7)},
  med(anyNA(xx), 7)))
unlink(big)

## ----- Whole collect.results: repo vs reader-only swap ------------------------
for (rd in c(A = rdA, B = rdB)) {
  e1 <- load_repo(); e2 <- load_repo(); swap(e2, "inla.read.binary.file", new_read)
  r1 <- e1$inla.collect.results(rd); r2 <- e2$inla.collect.results(rd)
  r1$misc$to.theta <- r1$misc$from.theta <- r2$misc$to.theta <- r2$misc$from.theta <- NULL
  cat("collect identical:", identical(r1, r2), "\n")
  t1 <- med(e1$inla.collect.results(rd), 5); t2 <- med(e2$inla.collect.results(rd), 5)
  p1 <- peak(e1$inla.collect.results(rd)); p2 <- peak(e2$inla.collect.results(rd))
  cat(sprintf("collect.results %s: old %.3f s (peak %.0f MB) new %.3f s (peak %.0f MB) ratio %.2fx\n",
    basename(dirname(dirname(rd))), t1, p1, t2, p2, t1 / t2))
}
