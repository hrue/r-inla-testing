source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/collect-results/common.R")
e <- load_repo()
invisible(e$inla.collect.results(rd))  # warm (file cache)
t0 <- system.time(r <- e$inla.collect.results(rd))
print(t0)
Rprof(file.path(scratch, "collect.prof"), interval = 0.005, memory.profiling = TRUE)
r <- e$inla.collect.results(rd)
Rprof(NULL)
s <- summaryRprof(file.path(scratch, "collect.prof"), memory = "both")
print(head(s$by.total, 40))
print(head(s$by.self, 25))
# per-collector timings
for (fn in c("inla.collect.fixed","inla.collect.lincomb","inla.collect.dic","inla.collect.cpo","inla.collect.gcpo","inla.collect.po","inla.collect.waic","inla.collect.random","inla.collect.predictor","inla.collect.hyperpar","inla.collect.misc","inla.collect.mlik","inla.collect.offset.linear.predictor")) {
  t <- system.time(for (i in 1:1) e[[fn]](rd))[3]
  cat(sprintf("%-40s %8.3f s\n", fn, t))
}
