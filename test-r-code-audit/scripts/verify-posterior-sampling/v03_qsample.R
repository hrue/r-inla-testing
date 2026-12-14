## Verify ps-one-binary-launch-per-config: binary start-up, per-config cost,
## share of the whole inla.posterior.sample() wall time, and an independent
## CHOLMOD sampler (variance and log-density agreement).
suppressPackageStartupMessages({library(INLA); library(Matrix)})
inla.setOption(num.threads = "2:1")
out <- "/private/tmp/claude-501/s/600391098748/scratchpad/audit/verify-posterior-sampling"
aud <- "/private/tmp/claude-501/s/600391098748/scratchpad/audit/posterior-sampling"
bin <- INLA:::inla.call.no.remote()
tv <- replicate(7, system.time(system(paste(shQuote(bin), "-V"), intern = TRUE, ignore.stderr = TRUE))[["elapsed"]])
cat("inla -V median:", median(tv), " min:", min(tv), "\n")
tt <- replicate(7, system.time(system("true"))[["elapsed"]])
cat("system('true') median:", median(tt), "\n")

for (ff in c(file.path(out, "fit_compact_small.rds"), file.path(aud, "fit_pois.rds"))) {
  fit <- readRDS(ff)
  cs <- fit$misc$configs
  Q <- cs$config[[1]]$Q
  cat("\n==", basename(ff), " n =", cs$n, " nconfig =", cs$nconfig, " class(Q) =", class(Q),
      " upper only:", isTriangular(Q, upper = TRUE), " lower only:", isTriangular(Q, upper = FALSE), " nconstr:", NROW(cs$constr$A), "\n")
  mu <- cs$config[[1]]$improved.mean
  for (n in c(1L, 30L, 1000L)) {
    t1 <- median(replicate(3, system.time(inla.qsample(n, Q = Q, mu = mu, constr = cs$constr,
      logdens = TRUE, selection = seq_len(nrow(Q))))[["elapsed"]]))
    cat(sprintf("  qsample n=%4d: %.3f s\n", n, t1))
  }
  ## whole call, default settings (parallel configs, seed 0)
  t_def <- system.time(r <- inla.posterior.sample(1000, fit))[["elapsed"]]
  t_ser <- system.time(r <- inla.posterior.sample(1000, fit, seed = 1L))[["elapsed"]]
  t_100 <- system.time(r <- inla.posterior.sample(100, fit))[["elapsed"]]
  cat(sprintf("  ps(1000) default: %.2f s   ps(1000, seed=1) serial: %.2f s   ps(100) default: %.2f s\n",
              t_def, t_ser, t_100))

  ## independent CHOLMOD sampler
  Qs <- forceSymmetric(as(Q, "CsparseMatrix"), uplo = "U")
  rq <- function(n, Qs, mu, constr) {
    L <- Cholesky(Qs, LDL = FALSE, perm = TRUE)
    m <- nrow(Qs)
    x <- as.matrix(solve(L, solve(L, matrix(rnorm(m * n), m, n), system = "Lt"), system = "Pt")) + mu
    if (!is.null(constr)) {
      A <- constr$A
      QiAt <- as.matrix(solve(L, t(A), system = "A"))
      H <- QiAt %*% solve(A %*% QiAt)
      x <- x - H %*% (A %*% x - constr$e)
    }
    x
  }
  tr <- median(replicate(5, system.time(rq(30, Qs, mu, cs$constr))[["elapsed"]]))
  cat(sprintf("  R CHOLMOD n=30: %.4f s\n", tr))
  set.seed(3)
  xr <- rq(2000, Qs, mu, cs$constr)
  xc <- inla.qsample(2000, Q = Q, mu = mu, constr = cs$constr, logdens = TRUE)
  vr <- apply(xr, 1, var); vc <- apply(xc$sample, 1, var)
  vq <- diag(cs$config[[1]]$Qinv)
  cat(sprintf("  var ratio R/C: median %.3f, 1-99%% [%.3f, %.3f]; R/diag(Qinv) median %.3f; C/diag(Qinv) median %.3f\n",
              median(vr / vc), quantile(vr / vc, 0.01), quantile(vr / vc, 0.99), median(vr / vq), median(vc / vq)))
  cat(sprintf("  mean diff R-C (in sd units): max %.3f\n", max(abs(rowMeans(xr) - rowMeans(xc$sample)) / sqrt(vq))))
  rm(fit, cs, Q, Qs, xr, xc); invisible(gc())
}
