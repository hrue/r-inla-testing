## inla.model.wrapper() (not exported): row-by-row sparse assignment loop
source("helpers.R")
e <- new.env(parent = asNamespace("INLA"))
sys.source(file.path(repo, "model-wrapper.R"), envir = e)
build_new <- function(covariates, Q, precision = 1e8) {
  covariates <- as.matrix(covariates)
  n <- nrow(covariates)
  nb <- ncol(covariates)
  N <- n + nb
  ## same entries as the loop: diagonal block, both off-diagonal blocks, lower-right block
  off <- -precision * covariates
  ii <- rep(seq_len(n), nb)
  jj <- n + rep(seq_len(nb), each = n)
  QQ <- sparseMatrix(i = c(seq_len(n), jj, ii), j = c(seq_len(n), ii, jj),
    x = c(rep(precision, n), as.vector(off), as.vector(off)), dims = c(N, N))
  QQ[(n + 1):N, (n + 1):N] <- precision * t(covariates) %*% covariates + Q
  QQ
}
for (n in c(250L, 500L, 1000L)) {
  X <- matrix(rnorm(n * 3), n, 3)
  Q <- diag(3)
  t_cur <- system.time(r0 <- e$inla.model.wrapper(covariates = X, Q = Q))[["elapsed"]]
  t_new <- system.time(q1 <- build_new(X, Q))[["elapsed"]]
  cat(sprintf("n = %4d: loop %.3f s, vectorised %.4f s, same matrix: %s\n", n, t_cur, t_new,
    isTRUE(all.equal(as.matrix(r0$f$Cmatrix), as.matrix(q1)))))
}
