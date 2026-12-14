## Contribution of each change to inla.collect.results (byte-compiled code)
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/collect-results/common.R")
envs <- list(
  repo = load_repo_c(),
  read_fix = load_partial_c("inla.read.binary.file"),
  read_list = load_partial_c(c("inla.read.binary.file", "inla.interpret.vector.list", "inla.interpret.vector"), patched = FALSE),
  read_list_cfg = load_partial_c(c("inla.read.binary.file", "inla.interpret.vector.list", "inla.interpret.vector",
                                   "inla.sparse.template", "inla.sparse.fill"), patched = TRUE),
  all = load_new_c())
ref <- envs$repo$inla.collect.results(rd)
for (nm in names(envs)) {
  r <- envs[[nm]]$inla.collect.results(rd)
  ok <- if (nm %in% c("read_list")) NA else same_result(ref, r)
  t <- tm(envs[[nm]]$inla.collect.results(rd), 5)
  cat(sprintf("%-14s %.3f s  peak +%4.0f MB  speed-up %.2fx  identical=%s\n", nm, t[1], t[2],
              tm0 <- if (nm == "repo") 1 else base[1] / t[1], ok))
  if (nm == "repo") base <- t
}
