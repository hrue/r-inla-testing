## Fit two small independent models (classic default strategy, compact) and
## check whether the configs carry non-NA skewness.
suppressPackageStartupMessages(library(INLA))
inla.setOption(num.threads = "2:1")
out <- "/private/tmp/claude-501/s/600391098748/scratchpad/audit/verify-posterior-sampling"
set.seed(7)
n <- 3000
g <- sample(1500, n, replace = TRUE)
tt <- sample(100, n, replace = TRUE)
x <- rnorm(n)
eta <- -0.5 + 0.4 * x + rnorm(1500, sd = 0.8)[g] + cos(tt / 15)
y <- rbinom(n, size = 5, prob = plogis(eta))
d <- data.frame(y, x, g, tt, Ntrials = 5)
fml <- y ~ 1 + x + f(g, model = "iid") + f(tt, model = "rw1")
t0 <- Sys.time()
fc <- inla(fml, family = "binomial", Ntrials = Ntrials, data = d, inla.mode = "classic",
  control.compute = list(config = TRUE, smtp = "taucs"))
cat("classic default fit:", format(Sys.time() - t0), "\n")
cs <- fc$misc$configs
cat("classic: n =", cs$n, " nconfig =", cs$nconfig, " strategy used:",
    fc$.args$control.inla$strategy, "\n")
sk <- cs$config[[1]]$skewness
cat("classic skewness NA share:", mean(is.na(sk)), " nonzero after round:",
    sum(round(sk[!is.na(sk)], 2) != 0), "\n")
t0 <- Sys.time()
fp <- inla(fml, family = "binomial", Ntrials = Ntrials, data = d,
  control.compute = list(config = TRUE))
cat("compact fit:", format(Sys.time() - t0), "\n")
cat("compact: nconfig =", fp$misc$configs$nconfig, " skew all NA:",
    all(is.na(fp$misc$configs$config[[1]]$skewness)), "\n")
cat("names(configs):", names(cs), "\n")
saveRDS(fc, file.path(out, "fit_classic_small.rds"))
saveRDS(fp, file.path(out, "fit_compact_small.rds"))
