source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/verify-core-preprocess/loader.R")
e <- load_src()
set.seed(3)
for (L in c(200, 2000)) {
  n <- 2e4
  d <- data.frame(y = rnorm(n), x = rnorm(n), g = factor(sample(1:L, n, TRUE)))
  t <- system.time(r <- e$inla(y ~ x + g, data = d, silent = 2L))[["elapsed"]]
  cat("L =", L, " wall =", round(t, 2), "\n"); print(round(r$cpu.used, 2))
}
n <- 1e6
d <- data.frame(y = rnorm(n), x1 = rnorm(n), x2 = rnorm(n), x3 = rnorm(n), x4 = rnorm(n), x5 = rnorm(n))
t <- system.time(r <- e$inla(y ~ x1 + x2 + x3 + x4 + x5, data = d, silent = 2L))[["elapsed"]]
cat("n=1e6 numeric wall =", round(t, 2), "\n"); print(round(r$cpu.used, 2))
