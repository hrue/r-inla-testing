## Benchmark: inla.readLines / inla.writeLines (id-names.dat for factor/character f() covariates)
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/collect-results/common.R")
e <- load_repo()
## Proposed reader for the SAME on-disk format: read the whole file as raw,
## scan the 4-byte length prefixes with integer arithmetic, and convert all
## strings in one vectorised step.
readLines_new <- function(filename) {
  if (!file.exists(filename)) return(NULL)
  sz <- file.info(filename)$size
  fp <- file(filename, "rb"); on.exit(close(fp))
  len <- readBin(fp, integer(), n = 1L)
  rest <- readBin(fp, raw(), n = sz - 4)
  ## fast path: if every string is ASCII then nchar == nbytes and the record
  ## starts can be found with a cheap scalar scan over the raw vector
  b <- as.integer(rest)
  starts <- integer(len); nb <- integer(len)
  pos <- 1L
  for (i in seq_len(len)) {
    nc <- b[pos] + 256L * (b[pos + 1L] + 256L * (b[pos + 2L] + 256L * b[pos + 3L]))
    starts[i] <- pos + 4L; nb[i] <- nc
    pos <- pos + 4L + nc
  }
  if (pos - 1L != length(rest) || any(b[sequence(nb, from = starts)] > 127L)) {
    ## non-ASCII or unexpected layout: use the original reader
    return(e$inla.readLines(filename))
  }
  out <- character(len)
  ok <- nb > 0L
  r <- rest[sequence(nb, from = starts)]
  f <- rep.int(seq_len(len), nb)
  out[ok] <- vapply(split(r, f), rawToChar, "")
  out
}
for (n in c(1e3, 1e4, 1e5)) {
  ids <- sprintf("subject_%06d", sample.int(1e6, n))
  ids[3] <- ""
  f <- file.path(scratch, "synth", sprintf("idnames_%d.dat", n))
  tw <- tm(e$inla.writeLines(f, ids), 3)
  stopifnot(identical(e$inla.readLines(f), ids), identical(readLines_new(f), ids))
  fmt(sprintf("inla.readLines n=%d", n), tm(e$inla.readLines(f), 3), tm(readLines_new(f), 3))
  cat(sprintf("   (inla.writeLines n=%d, Pre phase: %.3f s)\n", n, tw[1]))
}
