## Verify sn-cache-eager-and-slow-build: first-call cost in compact mode.
suppressPackageStartupMessages(library(INLA))
inla.setOption(num.threads = "2:1")
out <- "/private/tmp/claude-501/s/600391098748/scratchpad/audit/verify-posterior-sampling"
fp <- readRDS(file.path(out, "fit_compact_small.rds"))
env <- INLA:::inla.get.inlaEnv()
cat("sn.cache exists at start:", exists("sn.cache", envir = env), "\n")
t1 <- system.time(inla.posterior.sample(100, fp, seed = 1L))[["elapsed"]]
t2 <- system.time(inla.posterior.sample(100, fp, seed = 1L))[["elapsed"]]
rm("sn.cache", envir = env)
t3 <- system.time(inla.posterior.sample(100, fp, seed = 1L, skew.corr = FALSE))[["elapsed"]]
cat(sprintf("compact ps(100): first call %.2f s, second %.2f s, skew.corr=FALSE (no cache) %.2f s\n", t1, t2, t3))
tb <- replicate(3, { if (exists("sn.cache", envir = env)) rm("sn.cache", envir = env); system.time(INLA:::inla.create.sn.cache())[["elapsed"]] })
cat("inla.create.sn.cache():", tb, "\n")
