################################################################################
#
# Count how often inla() evaluates inla.getOption.default() (which calls
# parallel::detectCores(all.tests = TRUE, logical = FALSE)) and time it.
#
################################################################################

## ----- Configuration ----------------------------------------------------------
source("helpers.R")
inla.setOption(num.threads = "2:1")
ns <- asNamespace("INLA")

cnt <- new.env()
cnt$n <- 0L
cnt$t <- 0
orig <- get("inla.getOption.default", ns)
counted <- function() {
  t0 <- proc.time()[[3]]
  on.exit({
    cnt$n <- cnt$n + 1L
    cnt$t <- cnt$t + proc.time()[[3]] - t0
  })
  orig()
}
environment(counted) <- environment()
unlockBinding("inla.getOption.default", ns)
assign("inla.getOption.default", counted, envir = ns)

set.seed(1)
n <- 1000
d <- data.frame(y = rnorm(n), x = rnorm(n), g = sample(1:50, n, TRUE))
for (k in 1:2) {
  cnt$n <- 0L
  cnt$t <- 0
  t0 <- proc.time()[[3]]
  r <- inla(y ~ x + f(g, model = "iid"), data = d)
  el <- proc.time()[[3]] - t0
  cat(sprintf("run %d: inla() elapsed %.3f s, cpu.used Pre %.3f; getOption.default calls = %d, time in them = %.3f s\n",
    k, el, r$cpu.used[["Pre"]], cnt$n, cnt$t))
}
print(mb(
  detectCores_physical_alltests = parallel::detectCores(all.tests = TRUE, logical = FALSE),
  detectCores_default = parallel::detectCores(),
  getOption_one = inla.getOption("keep"),
  times = 50
))
