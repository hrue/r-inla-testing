## End-to-end context for finding 1: share of inla() wall time spent in inla.lincomb.section
suppressMessages(library(INLA)); inla.setOption(num.threads = "2:1")
set.seed(1); n <- 1e4
d <- data.frame(t = sample(200, n, TRUE), x = rnorm(n)); d$y <- sin(d$t / 30) + d$x + rnorm(n)
orig <- INLA:::inla.lincomb.section; tt <- 0
wrapped <- function(...) { t0 <- proc.time()[[3]]; on.exit(tt <<- tt + proc.time()[[3]] - t0); orig(...) }
assignInNamespace("inla.lincomb.section", wrapped, "INLA")
for (nlc in c(200, 1000, 3000)) {
  W <- matrix(0, nlc, 200); W[cbind(seq_len(nlc), sample(200, nlc, TRUE))] <- 1
  lc <- inla.make.lincombs(t = W, x = rnorm(nlc))
  tt <- 0
  tot <- system.time(r <- inla(y ~ x + f(t, model = "rw2", scale.model = TRUE), data = d, lincomb = lc))[["elapsed"]]
  cat(sprintf("nlc=%d: inla() total %.2f s, lincomb.section %.2f s (%.0f%%)\n", nlc, tot, tt, 100 * tt / tot))
}
