suppressMessages(library(INLA)); inla.setOption(num.threads = "2:1")
set.seed(1); n <- 500
d <- data.frame(y = rnorm(n), x = rnorm(n), id = sample(50, n, TRUE), t = sample(100, n, TRUE))
cat("distinct t:", length(unique(d$t)), "\n")
ok <- 0; for (k in 1:4) { r <- try(inla(y ~ x + f(id, model = "iid") + f(t, model = "rw2"), data = d, safe = FALSE), silent = TRUE); ok <- ok + !inherits(r, "try-error") }
cat("n500 ok", ok, "of 4\n")
inla.setOption(num.threads = "1:1")
ok <- 0; for (k in 1:4) { r <- try(inla(y ~ x + f(id, model = "iid") + f(t, model = "rw2"), data = d, safe = FALSE), silent = TRUE); ok <- ok + !inherits(r, "try-error") }
cat("n500 1 thread ok", ok, "of 4\n")
