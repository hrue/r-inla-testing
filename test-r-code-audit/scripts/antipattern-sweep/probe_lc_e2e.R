## End-to-end: inla() with many lincombs built by inla.make.lincombs(sparse A)
suppressMessages(library(INLA)); suppressMessages(library(Matrix)); inla.setOption(num.threads = "2:1")
set.seed(1); n <- 2000; m <- 500
d <- data.frame(y = rnorm(n), x = rnorm(n), id = sample(m, n, TRUE))
for (nlc in c(2000, 10000)) {
  A <- sparseMatrix(i = rep(1:nlc, each = 3), j = sample(m, 3 * nlc, TRUE), x = runif(3 * nlc), dims = c(nlc, m))
  t_make <- system.time(lc <- inla.make.lincombs(id = A))[["elapsed"]]
  t_fit <- system.time(fit <- inla(y ~ x + f(id, model = "iid", values = 1:m), data = d, lincomb = lc,
                                   control.inla = list(int.strategy = "eb")))[["elapsed"]]
  cat(sprintf("nlc=%d: make.lincombs %.2f s, inla() wall %.2f s, cpu.used Pre %.2f Running %.2f Post %.2f\n",
              nlc, t_make, t_fit, fit$cpu.used[["Pre"]], fit$cpu.used[["Running"]], fit$cpu.used[["Post"]]))
}
