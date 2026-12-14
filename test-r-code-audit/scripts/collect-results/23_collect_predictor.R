## End-to-end: repository inla.collect.predictor vs proposed rewrite
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/collect-results/common.R")
source(file.path(scratch, "synth.R"))
e <- load_repo_c()
p <- load_new_c()
## real inla() output (n = 1e5, 43-point marginals)
a <- e$inla.collect.predictor(rd); b <- p$inla.collect.predictor(rd)
stopifnot(identical(a, b))
fmt("real run n=1e5", tm(e$inla.collect.predictor(rd), 3), tm(p$inla.collect.predictor(rd), 3))
rm(a, b)
args <- commandArgs(TRUE)
sizes <- if (length(args)) as.integer(args) else c(1e4L, 1e5L, 3e5L)
for (m in sizes) {
  d <- make_pred_dir(m)
  a <- e$inla.collect.predictor(d); b <- p$inla.collect.predictor(d)
  stopifnot(identical(a, b)); rm(a, b); invisible(gc())
  fmt(sprintf("synthetic m=%d", m), tm(e$inla.collect.predictor(d), 3), tm(p$inla.collect.predictor(d), 3))
}
