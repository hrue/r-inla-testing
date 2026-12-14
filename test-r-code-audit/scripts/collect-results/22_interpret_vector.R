## Benchmark inla.interpret.vector (quantiles/mode/cdf) and the summary assembly
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/collect-results/common.R")
source(file.path(scratch, "synth.R"))
e <- load_repo()
p <- new.env(parent = e); sys.source(file.path(scratch, "proposed.R"), envir = p)
for (m in c(1e4, 1e5, 1e6)) {
  m <- as.integer(m)
  q <- e$inla.read.binary.file(make_quant_file(m))
  md <- e$inla.read.binary.file(make_quant_file(m, np = 1L, mode = TRUE))
  stopifnot(identical(e$inla.interpret.vector(q), p$inla.interpret.vector(q)),
            identical(e$inla.interpret.vector(md), p$inla.interpret.vector(md)))
  ## caller pattern: t(xx[, seq(2, len, by = 2), drop = FALSE])
  old_use <- function(q) { xx <- e$inla.interpret.vector(q); len <- dim(xx)[2L]; t(xx[, seq(2L, len, by = 2L), drop = FALSE]) }
  new_use <- function(q) p$inla.interpret.vector.values(q)$values
  stopifnot(identical(old_use(q), new_use(q)))
  fmt(sprintf("interpret.vector m=%d", m), tm(e$inla.interpret.vector(q)), tm(p$inla.interpret.vector(q)))
  fmt(sprintf("quantile cols m=%d", m), tm(old_use(q)), tm(new_use(q)))
}
