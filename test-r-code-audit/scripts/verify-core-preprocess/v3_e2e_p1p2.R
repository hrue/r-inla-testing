source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/verify-core-preprocess/loader.R")
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/verify-core-preprocess/patch_lib.R")
e0 <- load_src(); route_f(e0, "f_e0")
e1 <- load_src(); patch_P1(e1); route_f(e1, "f_e1")
e2 <- load_src(); patch_P1(e2); patch_P2(e2); route_f(e2, "f_e2")
envs <- list(cur = e0, P1 = e1, P1P2 = e2)
set.seed(1)
n <- 1000
dt <- data.frame(y = rnorm(n), x = rnorm(n), g = sample(1:50, n, TRUE))
ft <- y ~ x + f(g, model = "iid")
n <- 1e4; d30 <- data.frame(y = rnorm(n), x = rnorm(n))
for (j in 1:30) d30[[paste0("i", j)]] <- sample(1:100, n, TRUE)
f30 <- as.formula(paste("y ~ x +", paste0("f(i", 1:30, ", model = 'iid')", collapse = " + ")))
for (en in names(envs)) { invisible(envs[[en]]$inla(ft, data = dt, inla.call = "")); invisible(envs[[en]]$inla(f30, data = d30, inla.call = "")) }
## system counts
for (en in names(envs)) { cs <- count_system(envs[[en]]$inla(ft, data = dt, inla.call = "")); cat(en, "tiny Pre system calls:", cs$n, "\n") }
## interleaved timings
reps <- 7
res <- list()
for (r in 1:reps) for (en in names(envs)) {
  res[[length(res) + 1]] <- data.frame(env = en, scen = "tiny_pre", t = system.time(envs[[en]]$inla(ft, data = dt, inla.call = ""))[["elapsed"]])
  res[[length(res) + 1]] <- data.frame(env = en, scen = "f30_pre", t = system.time(envs[[en]]$inla(f30, data = d30, inla.call = ""))[["elapsed"]])
  res[[length(res) + 1]] <- data.frame(env = en, scen = "tiny_full", t = system.time(envs[[en]]$inla(ft, data = dt, silent = 2L))[["elapsed"]])
}
res <- do.call(rbind, res)
print(round(tapply(res$t, list(res$scen, res$env), median), 3))
print(round(tapply(res$t, list(res$scen, res$env), min), 3))
## identical fits
a <- e0$inla(ft, data = dt); b <- e2$inla(ft, data = dt)
cat("summary.fixed identical:", identical(a$summary.fixed, b$summary.fixed), " mlik identical:", identical(a$mlik, b$mlik), "\n")
