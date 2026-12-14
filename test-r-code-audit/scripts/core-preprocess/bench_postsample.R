## Side effect of P1+P2 outside inla(): inla.posterior.sample() calls
## inla.qsample() once per configuration, and each call re-runs
## detectCores() (via inla.getOption) and sw_vers (via inla.os) on macOS.
source("load_repo.R"); source("patches.R")
e0 <- load_repo()
e1 <- apply_patches(load_repo())
set.seed(1)
n <- 500
d <- data.frame(y = rnorm(n), x = rnorm(n), i = sample(1:50, n, TRUE), t = sample(1:40, n, TRUE))
r <- inla(y ~ x + f(i, model = "iid") + f(t, model = "rw1"), data = d,
          control.compute = list(config = TRUE), control.inla = list(int.strategy = "grid"))
cat("nconfig:", r$misc$configs$nconfig, "\n")
CNT <- new.env(); CNT$n <- 0L
suppressMessages(trace("system", tracer = quote(CNT$n <- CNT$n + 1L), print = FALSE, where = baseenv()))
CNT$n <- 0L; set.seed(2); s0 <- e0$inla.posterior.sample(200, r, seed = 1L, num.threads = "1:1"); n0 <- CNT$n
CNT$n <- 0L; set.seed(2); s1 <- e1$inla.posterior.sample(200, r, seed = 1L, num.threads = "1:1"); n1 <- CNT$n
untrace("system", where = baseenv())
cat("identical samples:", identical(s0, s1), "  system() calls cur/new:", n0, n1, "\n")
t0 <- t1 <- numeric(3)
for (k in 1:3) {
  t0[k] <- system.time(e0$inla.posterior.sample(200, r, seed = 1L, num.threads = "1:1"))[["elapsed"]]
  t1[k] <- system.time(e1$inla.posterior.sample(200, r, seed = 1L, num.threads = "1:1"))[["elapsed"]]
}
cat(sprintf("inla.posterior.sample(200): cur=%.3fs new=%.3fs speedup=%.2fx\n", median(t0), median(t1), median(t0)/median(t1)))
