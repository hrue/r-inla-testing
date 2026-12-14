################################################################################
#
# Prototype: sample a config's GMRF in R with Matrix::Cholesky (CHOLMOD)
# instead of launching the inla binary once per config. Checks that the
# constrained mean and the log-density agree with the C program, by feeding the
# R samples back through inla.qsample(sample = ...), and times both routes.
#
################################################################################

## ----- Configuration ----------------------------------------------------------
suppressPackageStartupMessages({
  library(INLA)
  library(Matrix)
})
inla.setOption(num.threads = "2:1")
out_dir <- "/private/tmp/claude-501/s/600391098748/scratchpad/audit/posterior-sampling"
fit <- readRDS(file.path(out_dir, "fit_pois.rds"))
cs <- fit$misc$configs

## ----- R sampler --------------------------------------------------------------
r_qsample <- function(n, Q, mu, constr = NULL) {
  ## Q holds one triangle only (as read by collect.results.R)
  upper <- all(Q@i <= rep(seq_len(ncol(Q)) - 1L, diff(Q@p)))
  Qs <- forceSymmetric(Q, uplo = if (upper) "U" else "L")
  L <- Cholesky(Qs, LDL = FALSE, perm = TRUE)
  m <- nrow(Q)
  z <- matrix(rnorm(m * n), m, n)
  ## x = mu + P' L^{-T} z
  x <- as.matrix(solve(L, solve(L, z, system = "Lt"), system = "Pt")) + mu
  log_det <- 2 * as.numeric(determinant(L, logarithm = TRUE, sqrt = TRUE)$modulus)
  cmean <- mu
  if (!is.null(constr)) {
    A <- constr$A
    QiAt <- as.matrix(solve(L, t(A), system = "A"))
    S <- A %*% QiAt
    H <- QiAt %*% solve(S)
    x <- x - H %*% (A %*% x - constr$e)
    cmean <- mu - H %*% (A %*% mu - constr$e)
  }
  list(sample = x, cmean = as.numeric(cmean), log_det = log_det)
}

## ----- Agreement with the C program -------------------------------------------
k <- 1
Q <- cs$config[[k]]$Q
mu <- cs$config[[k]]$improved.mean
set.seed(1)
rs <- r_qsample(30, Q, mu, cs$constr)
cq <- inla.qsample(sample = rs$sample, Q = Q, mu = mu, constr = cs$constr, logdens = TRUE)
cat("constraint satisfied:", max(abs(cs$constr$A %*% rs$sample - cs$constr$e)), "\n")
cat("constrained mean all.equal:", isTRUE(all.equal(as.numeric(cq$mean), rs$cmean)), "\n")
## log-density of the R samples under the C program's formula, recomputed in R
Qs <- forceSymmetric(Q, uplo = "U")
d <- rs$sample - mu
qf <- colSums(d * as.matrix(Qs %*% d))
ld_r <- -nrow(Q) / 2 * log(2 * pi) + 0.5 * rs$log_det - 0.5 * qf
cat("unconstrained part of log-density, C minus R (should be a constant):\n")
print(summary(as.numeric(cq$logdens) - ld_r))

## ----- Timing: one config, n = 30 ---------------------------------------------
t_c <- median(replicate(5, system.time(
  inla.qsample(30, Q = Q, mu = mu, constr = cs$constr, logdens = TRUE,
               selection = seq_len(nrow(Q))))[["elapsed"]]))
t_r <- median(replicate(5, system.time(r_qsample(30, Q, mu, cs$constr))[["elapsed"]]))
cat(sprintf("per config (n=30): binary %.3f s, R/CHOLMOD %.4f s, ratio %.0fx\n",
            t_c, t_r, t_c / t_r))
cat(sprintf("all %d configs: binary ~%.1f s, R/CHOLMOD ~%.2f s\n", cs$nconfig,
            cs$nconfig * t_c, cs$nconfig * t_r))

## ----- Constraint correction as in inla.dmvnorm() (R/qsample.R) ---------------
A <- cs$constr$A
L <- Cholesky(Qs, LDL = FALSE, perm = TRUE)
S_At <- as.matrix(solve(L, t(A), system = "A"))
ASA <- A %*% S_At
AX <- A %*% rs$sample
b <- sapply(seq_len(ncol(AX)), function(j) {
  r <- AX[, j] - A %*% mu
  -nrow(A) / 2 * log(2 * pi) - 0.5 * determinant(ASA)$modulus - 0.5 * t(r) %*% solve(ASA, r)
})
dd <- -0.5 * determinant(A %*% t(A))$modulus
ld_rc <- ld_r + dd - b
cat("log-density incl. constraint correction, all.equal to C:",
    isTRUE(all.equal(as.numeric(cq$logdens), as.numeric(ld_rc))), "\n")
print(summary(as.numeric(cq$logdens) - as.numeric(ld_rc)))
