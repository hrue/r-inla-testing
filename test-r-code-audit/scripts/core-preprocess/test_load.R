source("load_repo.R")
e <- load_repo()
set.seed(1)
n <- 1000
d <- data.frame(y = rnorm(n), x = rnorm(n), i = sample(1:50, n, TRUE))
for (k in 1:3) { r <- e$inla(y ~ x + f(i, model = "iid"), data = d); print(r$cpu.used) }
for (k in 1:2) { r <- inla(y ~ x + f(i, model = "iid"), data = d); print(r$cpu.used) }
