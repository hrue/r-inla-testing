suppressMessages(library(INLA)); inla.setOption(num.threads = "2:1")
set.seed(1); n <- 1000
d <- data.frame(y = rnorm(n), x = rnorm(n), id = sample(50, n, TRUE), t = sample(100, n, TRUE))
ok <- 0; for (k in 1:8) { r <- try(inla(y ~ x + f(id, model = "iid") + f(t, model = "rw2"), data = d), silent = TRUE); ok <- ok + !inherits(r, "try-error") }
cat("ok", ok, "of 8\n")
ok <- 0; for (k in 1:8) { r <- try(inla(y ~ x + f(id, model = "iid"), data = d), silent = TRUE); ok <- ok + !inherits(r, "try-error") }
cat("iid only ok", ok, "of 8\n")
