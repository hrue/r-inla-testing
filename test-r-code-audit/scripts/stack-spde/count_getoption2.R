suppressMessages(library(INLA))
inla.setOption(num.threads = "2:1")
cnt <- new.env(); cnt$n <- 0
trace("detectCores", quote(cnt$n <- cnt$n + 1), where = asNamespace("parallel"), print = FALSE)
set.seed(1); n <- 1000
d <- data.frame(y = rnorm(n), x = rnorm(n))
for (k in 1:10) d[[paste0("g", k)]] <- sample(1:20, n, TRUE)
fml <- as.formula(paste("y ~ x +", paste0("f(g", 1:10, ", model = 'iid')", collapse = " + ")))
r <- inla(fml, data = d)
cat("10 f() terms: detectCores calls:", cnt$n, " Pre:", r$cpu.used[["Pre"]], "\n")
cnt$n <- 0
r <- inla(fml, data = d, control.compute = list(dic = TRUE, waic = TRUE, cpo = TRUE, config = TRUE))
cat("10 f() + dic/waic/cpo/config: detectCores calls:", cnt$n, " Pre:", r$cpu.used[["Pre"]], " Post:", r$cpu.used[["Post"]], "\n")
cnt$n <- 0
s <- inla.posterior.sample(10, r)
cat("inla.posterior.sample(10): detectCores calls:", cnt$n, "\n")
