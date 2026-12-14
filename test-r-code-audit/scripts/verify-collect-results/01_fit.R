## Fits with keep = TRUE so the result directories can be re-collected
suppressPackageStartupMessages(library(INLA))
inla.setOption(num.threads = "2:1")
out <- "/private/tmp/claude-501/s/600391098748/scratchpad/audit/verify-collect-results"
set.seed(1)
n <- 1e5
nsub <- 1e4
df <- data.frame(
  x1 = rnorm(n), x2 = rnorm(n),
  fac = factor(sample(letters[1:8], n, TRUE)),
  sub = sample.int(nsub, n, TRUE),
  t = sample.int(200, n, TRUE)
)
u <- rnorm(nsub, sd = 0.5)
df$y <- rpois(n, exp(0.2 + 0.3 * df$x1 - 0.2 * df$x2 + u[df$sub] + sin(df$t / 30)))
form <- y ~ x1 + x2 + fac + f(sub, model = "iid") + f(t, model = "rw2", scale.model = TRUE)

## A: defaults
d <- file.path(out, "fitA"); unlink(d, recursive = TRUE)
tA <- system.time(rA <- inla(form, family = "poisson", data = df, keep = TRUE, working.directory = d))
cat("fitA (defaults) elapsed:", tA[3], "\n"); print(rA$cpu.used)
## B: common extras
d <- file.path(out, "fitB"); unlink(d, recursive = TRUE)
tB <- system.time(rB <- inla(form, family = "poisson", data = df, keep = TRUE, working.directory = d,
  control.predictor = list(compute = TRUE),
  control.compute = list(dic = TRUE, waic = TRUE, cpo = TRUE, config = TRUE, return.marginals.predictor = TRUE)))
cat("fitB (extras) elapsed:", tB[3], "\n"); print(rB$cpu.used)
saveRDS(list(tA = tA, cpuA = rA$cpu.used, tB = tB, cpuB = rB$cpu.used), file.path(out, "fit_times.rds"))
