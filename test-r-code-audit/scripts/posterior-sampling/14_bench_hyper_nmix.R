################################################################################
#
# Benchmark (a) the per-row apply() in inla.hyperpar.sample() and (b) the
# double scalar loop and row summaries in inla.nmix.lambda.fitted(), against
# matrix-product versions. Inputs mimic the shapes used by those functions.
#
################################################################################

## ----- Configuration ----------------------------------------------------------
set.seed(1)
tm <- function(expr) system.time(expr)[["elapsed"]]

## ----- (a) inla.hyperpar.sample: theta = A z + m for every sample -------------
p <- 4
ns <- 1e5
A <- qr.Q(qr(matrix(rnorm(p * p), p))) %*% diag(sqrt(runif(p)), p, p)
m <- rnorm(p)
z <- matrix(rnorm(ns * p), ns, p)
t_old <- tm({
  th_old <- apply(z, 1L, function(x, A, m) A %*% x + m, A = A, m = m)
  th_old <- t(th_old)
})
t_new <- tm(th_new <- z %*% t(A) + rep(m, each = ns))
cat(sprintf("hyperpar.sample p=%d ns=%g: old %.3f s  new %.4f s  ratio %.0fx  all.equal=%s  identical=%s\n",
            p, ns, t_old, t_new, t_old / t_new, isTRUE(all.equal(th_old, th_new)),
            identical(th_old, th_new)))
t_new2 <- tm(th_new2 <- t(A %*% t(z) + m))
cat(sprintf("  variant t(A %%*%% t(z) + m): %.4f s identical=%s\n", t_new2, identical(th_old, th_new2)))

## ----- (b) inla.nmix.lambda.fitted --------------------------------------------
n_data <- 1000
sample_size <- 2000
lambda_covs <- cbind(1, matrix(rnorm(n_data * 2), n_data, 2))
hyp <- matrix(rnorm(sample_size * 3), sample_size, 3,
              dimnames = list(paste0("sample:", 1:sample_size), NULL))
old_nmix <- function() {
  fitted.posteriors <- matrix(-1.0000, nrow = n_data, ncol = sample_size)
  for (i in 1:n_data) {
    obs <- lambda_covs[i, ]
    for (j in 1:sample_size) {
      post <- hyp[j, ]
      fitted.posteriors[i, j] <- sum(obs * post)
    }
  }
  fitted.posteriors <- as.data.frame(fitted.posteriors)
  fitted.posteriors <- exp(fitted.posteriors)
  meds <- round(apply(fitted.posteriors, 1, median), 4)
  means <- round(rowMeans(fitted.posteriors), 4)
  sds <- round(apply(fitted.posteriors, 1, sd), 4)
  q025 <- round(apply(fitted.posteriors, 1, quantile, probs = 0.025), 4)
  q500 <- round(apply(fitted.posteriors, 1, quantile, probs = 0.500), 4)
  q975 <- round(apply(fitted.posteriors, 1, quantile, probs = 0.975), 4)
  data.frame(mean = means, sd = sds, q025 = q025, q500 = q500, q975 = q975)
}
new_nmix <- function() {
  fp <- exp(tcrossprod(lambda_covs, hyp))
  dimnames(fp) <- NULL
  q <- apply(fp, 1, quantile, probs = c(0.025, 0.5, 0.975), names = FALSE)
  data.frame(mean = round(rowMeans(fp), 4), sd = round(apply(fp, 1, sd), 4),
             q025 = round(q[1, ], 4), q500 = round(q[2, ], 4), q975 = round(q[3, ], 4))
}
t_old <- tm(r_old <- old_nmix())
t_new <- tm(r_new <- new_nmix())
cat(sprintf("nmix.lambda.fitted %d x %d: old %.2f s  new %.2f s  ratio %.1fx  all.equal=%s\n",
            n_data, sample_size, t_old, t_new, t_old / t_new,
            isTRUE(all.equal(r_old, r_new, check.attributes = FALSE))))
