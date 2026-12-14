################################################################################
#
# Same Poisson model as 00_fit.R but in classic mode, so the configs carry
# skewness and inla.posterior.sample() uses the skew-normal correction path.
#
################################################################################

## ----- Configuration ----------------------------------------------------------
suppressPackageStartupMessages(library(INLA))
inla.setOption(num.threads = "2:1")
out_dir <- "/private/tmp/claude-501/s/600391098748/scratchpad/audit/posterior-sampling"
set.seed(1)

## ----- Poisson model, classic mode --------------------------------------------
n <- 9000
n_iid <- 10000
idx <- sample(n_iid, n, replace = TRUE)
z <- runif(n)
tt <- sample(200, n, replace = TRUE)
u <- rnorm(n_iid, sd = 1)
eta <- -1.5 + 0.3 * z + u[idx] + sin(tt / 30)
y <- rpois(n, exp(eta))
dat <- data.frame(y, z, idx, tt)
t0 <- Sys.time()
fit <- inla(
  y ~ 1 + z + f(idx, model = "iid", values = 1:n_iid) + f(tt, model = "rw2"),
  family = "poisson", data = dat, inla.mode = "classic",
  control.inla = list(strategy = "simplified.laplace"),
  control.compute = list(config = TRUE, smtp = "taucs"),
  control.predictor = list(compute = TRUE)
)
print(Sys.time() - t0)
cs <- fit$misc$configs
print(c(n = cs$n, nconfig = cs$nconfig, preopt = isTRUE(cs$.preopt)))
sk <- cs$config[[1]]$skewness
print(summary(sk))
print(length(unique(round(sk[!is.na(sk)], 2))))
saveRDS(fit, file.path(out_dir, "fit_pois_classic.rds"))
