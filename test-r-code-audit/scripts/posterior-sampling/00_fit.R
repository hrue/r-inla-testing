################################################################################
#
# Fit the benchmark models used by the posterior-sampling audit: a Poisson
# model with about 2e4 latent nodes (non-zero skewness) and a Gaussian model,
# both with control.compute = list(config = TRUE).
#
################################################################################

## ----- Configuration ----------------------------------------------------------
suppressPackageStartupMessages(library(INLA))
inla.setOption(num.threads = "2:1")
out_dir <- "/private/tmp/claude-501/s/600391098748/scratchpad/audit/posterior-sampling"
set.seed(1)

## ----- Poisson model, ~2e4 latent nodes ---------------------------------------
n <- 9000
n_iid <- 10000
idx <- sample(n_iid, n, replace = TRUE)
z <- runif(n)
tt <- sample(200, n, replace = TRUE)
u <- rnorm(n_iid, sd = 0.3)
eta <- 0.5 + 0.3 * z + u[idx] + sin(tt / 30)
y <- rpois(n, exp(eta))
dat <- data.frame(y, z, idx, tt)

t0 <- Sys.time()
fit_pois <- inla(
  y ~ 1 + z + f(idx, model = "iid", values = 1:n_iid) + f(tt, model = "rw2"),
  family = "poisson",
  data = dat,
  control.compute = list(config = TRUE, return.marginals.predictor = TRUE),
  control.predictor = list(compute = TRUE)
)
print(Sys.time() - t0)
print(fit_pois$misc$configs$n)
print(fit_pois$misc$configs$nconfig)
print(fit_pois$misc$configs$contents)
print(summary(fit_pois$misc$configs$config[[1]]$skewness))
saveRDS(fit_pois, file.path(out_dir, "fit_pois.rds"))
