## End-to-end inla.collect.results: repository vs all proposed changes
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/collect-results/common.R")
e <- load_repo(); p <- load_new()
a <- e$inla.collect.results(rd); b <- p$inla.collect.results(rd)
stopifnot(same_result(a, b)); cat("identical (modulo closure envs): TRUE\n")
rm(a, b)
fmt("inla.collect.results n=1e5", tm(e$inla.collect.results(rd), 5), tm(p$inla.collect.results(rd), 5))
for (fn in c("inla.collect.predictor", "inla.collect.misc", "inla.collect.random")) {
  stopifnot(fn != "inla.collect.misc" || same_result(list(misc = e[[fn]](rd)), list(misc = p[[fn]](rd))))
  fmt(fn, tm(e[[fn]](rd), 5), tm(p[[fn]](rd), 5))
}
