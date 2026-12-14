################################################################################
#
# Benchmark inla.knmodels.sample() type 4 (and 1): the repository version
# builds the dense (mn x mn) Kronecker eigenvector matrix and multiplies by
# it. The proposed version uses vec(Vs Y Vt') with the same random numbers
# drawn in the same order. Same RNG stream, so outputs agree to rounding.
#
################################################################################

## ----- Configuration ----------------------------------------------------------
suppressPackageStartupMessages({
  library(INLA)
  library(Matrix)
})
repo_r <- "/Users/haziqj/GitHub/r-inla/.claude/worktrees/r-inla-speed-audit-42a1c5/rinla/R"
e <- new.env(parent = asNamespace("INLA"))
sys.source(file.path(repo_r, "knmodels.sample.R"), envir = e)

## ----- Proposed space-time draw for type 4 ------------------------------------
st_draw_type4 <- function(ev.t, ev.s) {
  ## identical selection of eigenpairs and identical rnorm() call
  m <- length(ev.t$values)
  n <- length(ev.s$values)
  vals <- rep(ev.t$values, each = n) * rep(ev.s$values, m)
  jj <- which(vals > sqrt(.Machine$double.eps))
  y <- rnorm(length(jj), 0, 1 / sqrt(vals[jj]))
  Y <- numeric(n * m)
  Y[jj] <- y
  dim(Y) <- c(n, m)  # Y[b, a]: b = space index (fast), a = time index (slow)
  as.vector(ev.s$vectors %*% Y %*% t(ev.t$vectors))
}

## ----- Lattice graph and benchmark --------------------------------------------
lattice <- function(k) {
  g <- expand.grid(r = 1:k, c = 1:k)
  idx <- function(r, c) (c - 1) * k + r
  i <- c(); j <- c()
  for (r in 1:k) for (c in 1:k) {
    if (r < k) { i <- c(i, idx(r, c)); j <- c(j, idx(r + 1, c)) }
    if (c < k) { i <- c(i, idx(r, c)); j <- c(j, idx(r, c + 1)) }
  }
  sparseMatrix(i = c(i, j), j = c(j, i), x = 1, dims = c(k^2, k^2))
}
for (k in c(10L, 14L)) {
  G <- lattice(k)
  m <- 20L
  n <- k^2
  ## shared eigen decompositions so only the space-time part is compared
  set.seed(1)
  R.t <- crossprod(diff(Diagonal(m), lag = 1, differences = 1))
  R.t <- inla.scale.model(R.t, constr = list(A = matrix(1, 1, m), e = 0))
  ev.t <- eigen(as.matrix(R.t))
  R.s <- inla.scale.model(Diagonal(n, colSums(G)) - G, constr = list(A = matrix(1, 1, n), e = 0))
  ev.s <- eigen(as.matrix(R.s))
  set.seed(5)
  t_old <- system.time(r_old <- e$inla.knmodels.sample(m = m, type = 4, ev.t = ev.t, ev.s = ev.s))[["elapsed"]]
  ## replay the RNG draws made before the space-time draw in the old code
  set.seed(5)
  invisible(rnorm(sum(ev.t$values > sqrt(.Machine$double.eps))))  # t.str
  invisible(rnorm(m))                                                # t.iid
  invisible(rnorm(n))                                                # s.iid
  invisible(rnorm(sum(ev.s$values > sqrt(.Machine$double.eps))))  # s.str
  t_new <- system.time(st_new <- st_draw_type4(ev.t, ev.s))[["elapsed"]]
  cat(sprintf("type 4, n=%d regions, m=%d times (mn=%d): old %.2f s  new %.4f s  ratio %.0fx  all.equal=%s\n",
              n, m, n * m, t_old, t_new, t_old / t_new,
              isTRUE(all.equal(r_old$x$spacetime, st_new))))
}
