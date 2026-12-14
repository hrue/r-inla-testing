source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/verify-core-preprocess/loader.R")
e <- load_src()
cat("src version:", e$inla.version("version"), "\n")
set.seed(1)
n <- 1000
d <- data.frame(y = rnorm(n), x = rnorm(n), g = sample(1:50, n, TRUE))
## Pre only
cs <- count_system(r <- e$inla(y ~ x + f(g, model = "iid"), data = d, inla.call = "", keep = FALSE))
print(cs)
## full run
cs2 <- count_system(r2 <- e$inla(y ~ x + f(g, model = "iid"), data = d))
print(cs2)
print(r2$cpu.used)
