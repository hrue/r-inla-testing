source("load_repo.R")
e <- load_repo()
set.seed(1)
n <- 1e6
d <- data.frame(y = rnorm(n), x1 = rnorm(n), x2 = rnorm(n), x3 = rnorm(n), x4 = rnorm(n), x5 = rnorm(n))
fml <- y ~ x1 + x2 + x3 + x4 + x5
invisible(e$inla(y ~ 1, data = d[1:100, , drop = FALSE], inla.call = ""))
for (k in 1:4) { gc(); t0 <- proc.time(); invisible(e$inla(fml, data = d, inla.call = "")); print(proc.time() - t0) }
