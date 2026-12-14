source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/stack-spde/setup.R")
## inla.matern.cov oscillating branch: 10000-step accumulation loop
x <- seq(0, 2, length.out = 500)
matern_osc_new <- function(nu, kappa, x, d = 1, norm.corr = FALSE, theta) {
  y <- abs(x)
  freq.max <- 1000 / max(y); freq.n <- 10000
  w <- seq(0, freq.max, length.out = freq.n); dw <- w[2] - w[1]
  spec <- 1 / (2 * pi)^d / (kappa^4 + 2 * kappa^2 * cos(pi * theta) * w^2 + w^4)^((nu + d / 2) / 2)
  covariance <- if (d == 1L) y * 0 + spec[1] * dw else y * 0
  k <- 2:freq.n
  ## chunked matrix-vector product instead of 9999 vector updates
  for (ch in split(k, ceiling(seq_along(k) / 1000))) {
    if (d == 1L) {
      covariance <- covariance + as.vector(cos(outer(y, w[ch])) %*% (2 * spec[ch] * dw))
    } else {
      covariance <- covariance + as.vector(besselJ(outer(y, w[ch]), 0) %*% (w[ch] * spec[ch] * dw))
    }
  }
  noise.variance <- if (norm.corr) 1 / covariance[1] else 1
  covariance * noise.variance
}
for (d in 1:2) {
  o <- e$inla.matern.cov(1, 2, x, d = d, theta = 0.3); nw <- matern_osc_new(1, 2, x, d = d, theta = 0.3)
  cmp(sprintf("matern.cov oscillating d=%d len(x)=500", d),
      function() e$inla.matern.cov(1, 2, x, d = d, theta = 0.3), function() matern_osc_new(1, 2, x, d = d, theta = 0.3),
      paste("all.equal", isTRUE(all.equal(o, nw))), reps = 1)
}
## inla.group.dist interpreted while loop
for (N in c(1e5, 1e6)) {
  set.seed(1); xg <- round(rnorm(N), 3)
  cat(sprintf("inla.group.dist N=%g: %.2f s\n", N, tm(e$inla.group.dist(xg, dist.min = 0.01), 1)))
}
