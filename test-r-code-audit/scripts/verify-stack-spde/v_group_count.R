suppressPackageStartupMessages(library(INLA))
inla.setOption(num.threads = "2:1")
cnt <- 0
trace("inla.group", tracer = quote(cnt <<- cnt + 1), print = FALSE, where = asNamespace("INLA")); trace("inla.group", tracer = quote(cnt <<- cnt + 1), print = FALSE)
set.seed(1); n <- 2000; d <- data.frame(x = rnorm(n)); d$y <- sin(d$x) + rnorm(n)
r <- inla(y ~ f(inla.group(x, n = 25), model = "rw2"), data = d)
cat("inla.group calls per inla():", cnt, "\n")
