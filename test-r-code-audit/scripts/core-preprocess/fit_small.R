suppressPackageStartupMessages(library(INLA))
inla.setOption(num.threads = "2:1")
print(inla.binary.path())
set.seed(1)
n <- 1000
d <- data.frame(y = rnorm(n), x = rnorm(n), i = sample(1:50, n, TRUE))
r <- inla(y ~ x + f(i, model = "iid"), data = d)
print(r$cpu.used)
