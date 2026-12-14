source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/antipattern-sweep/load_repo.R")
e <- compile_env(load_repo())
library(microbenchmark)
print(body(parallel::detectCores))
print(summary(microbenchmark(getOption_repo = e$inla.getOption("num.threads"),
                             getOption_installed = INLA::inla.getOption("num.threads"),
                             detectCores = parallel::detectCores(all.tests = TRUE, logical = FALSE),
                             default = e$inla.getOption.default(), times = 50), unit = "ms")[, c("expr", "median", "mean")])
## count calls during an inla() fit
cnt <- 0L
trace_env <- e
orig <- e$inla.getOption
e$inla.getOption <- function(...) { cnt <<- cnt + 1L; orig(...) }
environment(e$inla.getOption) <- environment()
inla.setOption(num.threads = "2:1")
set.seed(1); n <- 1000
d <- data.frame(y = rnorm(n), x = rnorm(n), id = sample(50, n, TRUE), t = sample(100, n, TRUE))
t0 <- proc.time()
fit <- e$inla(y ~ x + f(id, model = "iid") + f(t, model = "rw2"), data = d)
print(proc.time() - t0)
cat("inla.getOption calls in one inla() fit:", cnt, "\n")
print(fit$cpu.used)
