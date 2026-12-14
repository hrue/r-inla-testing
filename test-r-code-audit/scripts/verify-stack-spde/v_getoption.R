source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/verify-stack-spde/common.R")
inla.setOption(num.threads = "2:1")
## Time a single detectCores and a single getOption (installed)
library(microbenchmark)
print(microbenchmark(
  dc = parallel::detectCores(all.tests = TRUE, logical = FALSE),
  get = inla.getOption("keep"),
  set = inla.setOption("keep", FALSE),
  times = 50), signif = 3)
## Does the installed version match source?
eo <- src_env("options.R")
cat("installed getOption.default identical body to source: ",
    identical(deparse(body(INLA:::inla.getOption.default)), deparse(body(eo$inla.getOption.default))), "\n")
cat("installed getOption identical body to source: ",
    identical(deparse(body(INLA:::inla.getOption)), deparse(body(eo$inla.getOption))), "\n")
## Count detectCores calls during real inla() fits
cnt <- 0
trace(parallel::detectCores, tracer = quote(cnt <<- cnt + 1), print = FALSE, where = asNamespace("INLA"))
set.seed(1)
n <- 500
d <- data.frame(y = rnorm(n), x = rnorm(n), g = sample(1:50, n, TRUE), t = sample(1:30, n, TRUE)); d$t2 <- d$t
fit_time <- function(formula, fam = "gaussian") {
  cnt <<- 0
  tt <- system.time(r <- inla(formula, data = d, family = fam))[[3]]
  c(calls = cnt, wall = tt, pre = as.numeric(r$cpu.used[["Pre"]]), run = as.numeric(r$cpu.used[["Running"]]), post = as.numeric(r$cpu.used[["Post"]]))
}
inla(y ~ x, data = d)  # warm up
print(rbind(
  fixed = fit_time(y ~ x),
  one_f = fit_time(y ~ x + f(g, model = "iid")),
  three_f = fit_time(y ~ x + f(g, model = "iid") + f(t, model = "rw1") + f(t2, model = "ar1"))
))
