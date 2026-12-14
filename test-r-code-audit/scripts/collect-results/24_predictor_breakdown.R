## Isolate contributions inside inla.collect.predictor (byte-compiled)
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/collect-results/common.R")
source(file.path(scratch, "synth.R"))
envs <- list(
  repo = load_repo_c(),
  read_fix = load_partial_c("inla.read.binary.file"),
  read_list = load_partial_c(c("inla.read.binary.file", "inla.interpret.vector.list"), patched = TRUE),
  all = load_new_c())
for (m in c(1e5L, 3e5L)) {
  d <- make_pred_dir(m)
  ref <- envs$repo$inla.collect.predictor(d)
  base <- NULL
  for (nm in names(envs)) {
    stopifnot(identical(ref, envs[[nm]]$inla.collect.predictor(d)))
    t <- tm(envs[[nm]]$inla.collect.predictor(d), 3)
    if (is.null(base)) base <- t
    cat(sprintf("m=%d %-10s %.3f s  cumulative speed-up %.2fx\n", m, nm, t[1], base[1] / t[1]))
  }
  rm(ref); invisible(gc())
}
