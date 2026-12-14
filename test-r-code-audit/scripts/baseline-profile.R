suppressMessages(library(INLA))
inla.setOption(num.threads = "4:1")
set.seed(1)
n <- 2e5
d <- data.frame(y = rnorm(n), x1 = rnorm(n), x2 = rnorm(n), x3 = rnorm(n), f1 = factor(sample(letters[1:10], n, TRUE)), g = sample(1:5000, n, TRUE), t = sample(1:300, n, TRUE))
Rprof("p_fit.out", interval = 0.005, line.profiling = FALSE)
r1 <- inla(y ~ x1 + x2 + x3 + f1 + f(g, model = "iid") + f(t, model = "rw2"), data = d,
  control.predictor = list(compute = TRUE), control.compute = list(config = TRUE, dic = TRUE, waic = TRUE, cpo = TRUE, return.marginals.predictor = TRUE))
Rprof(NULL)
print(r1$cpu.used)
s <- summaryRprof("p_fit.out")
print(head(s$by.total, 45))
print(head(s$by.self, 25))
saveRDS(r1, "fit_big.rds", compress = FALSE)
