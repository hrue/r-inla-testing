## Test Poisson log-normal likelihood
## Compares:
##   Model 1: Poisson + per-observation iid random effect (reference)
##   Model 2: poissonlognormal likelihood 

library(INLA)

pln_summary <- function(m, label) {
    cat(sprintf("  %-20s intercept=%.4f  prec=%.4f  DIC=%.1f\n",
                label,
                m$summary.fixed[1, "mean"],
                inla.mmarginal(m$marginals.hyperpar[[1]]),
                m$dic$dic))
}

## ============================================================
## Large-rate data  (beta0=5, sigma=1, mean(y) ~ 231)
## ============================================================
cat("=== Large-rate data (beta0=5, sigma=1) ===\n")
set.seed(42)
n          <- 20000
beta0_true <- 2.0
sigma_true <- 0.5
prec_true  <- 1 / sigma_true^2

u <- rnorm(n, 0, sigma_true)
y <- rpois(n, exp(beta0_true + u))
cat(sprintf("  n=%d  mean(y)=%.1f  fraction zero=%.3f\n\n",
            n, mean(y), mean(y == 0)))

cat("  True: intercept=5.0  prec=1.0\n\n")

hyper = list(prec = list(
                 initial = 10,
                 prior = "pc.prec", 
                 param = c(0.5, 0.01), 
                 fixed = FALSE))


## Poisson + iid (reference)
idx <- 1:n
m <- inla(y ~ 1 + f(idx, model = "iid"),
           family          = "poisson",
           data            = data.frame(y = y, idx = idx),
           control.compute = list(dic = TRUE))

nq <- 11
cat("nq ", nq, "\n")
mq <- inla(y ~ 1,
           family          = "poisson",
           control.family = list(control.mix = list(
                                     model = "gaussian",
                                     integrator = "quadrature", 
                                     npoints = nq, 
                                     hyper = hyper)),
           safe = FALSE, 
           verbose = TRUE, 
           data            = data.frame(y = y),
           control.compute = list(dic = TRUE))

