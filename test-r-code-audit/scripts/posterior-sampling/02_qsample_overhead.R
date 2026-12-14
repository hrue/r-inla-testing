################################################################################
#
# How much of inla.posterior.sample() is per-config process overhead? Time
# inla.qsample() for one config at several n, and the bare binary start-up.
#
################################################################################

## ----- Configuration ----------------------------------------------------------
suppressPackageStartupMessages(library(INLA))
inla.setOption(num.threads = "2:1")
out_dir <- "/private/tmp/claude-501/s/600391098748/scratchpad/audit/posterior-sampling"
fit <- readRDS(file.path(out_dir, "fit_pois.rds"))
cs <- fit$misc$configs
k <- 1
Q <- cs$config[[k]]$Q
mu <- cs$config[[k]]$improved.mean

## ----- Timing of qsample at several n -----------------------------------------
for (n in c(1, 30, 300, 1000)) {
  tm <- replicate(5, system.time(inla.qsample(n, Q = Q, mu = mu, constr = cs$constr,
                                              logdens = TRUE,
                                              selection = seq_len(nrow(Q))))[["elapsed"]])
  cat("n =", n, " median elapsed =", median(tm), "\n")
}

## ----- Bare binary start-up ---------------------------------------------------
bin <- INLA:::inla.call.no.remote()
tm <- replicate(10, system.time(system(paste(shQuote(bin), "-V"), intern = TRUE,
                                       ignore.stderr = TRUE))[["elapsed"]])
cat("binary -V median elapsed =", median(tm), "\n")

## ----- R-side preprocessing of Q ----------------------------------------------
print(system.time(for (i in 1:33) Qt <- INLA:::inla.sparse.check(Q)))
print(system.time(for (i in 1:33) INLA:::inla.write.fmesher.file(Qt, filename = tempfile())))
print(system.time(for (i in 1:33) INLA:::inla.as.dgTMatrix(Qt)))
