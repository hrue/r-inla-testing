################################################################################
#
# Finding config-sparse-template: sparseMatrix() per config vs a CSC template
#
################################################################################

## ----- Configuration ----------------------------------------------------------
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/verify-collect-results/common.R")
patched <- "/private/tmp/claude-501/s/600391098748/scratchpad/audit/collect-results/collect.results.patched.R"
tmpl_fn <- function(i, j, n) {
  P <- sparseMatrix(i = i, j = j, x = as.double(seq_along(i)), dims = c(n, n), index1 = FALSE, repr = "C")
  perm <- as.integer(P@x)
  if (length(perm) != length(i)) P <- NULL
  list(P = P, perm = perm, n = n, nz = length(i))
}
fill_fn <- function(tmpl, i, j, x) {
  if (is.null(tmpl$P) || length(x) != tmpl$nz)
    return(sparseMatrix(i = i, j = j, x = x, dims = c(tmpl$n, tmpl$n), index1 = FALSE, repr = "C"))
  Q <- tmpl$P; Q@x <- x[tmpl$perm]; Q
}
old_fn <- function(i, j, x, n) sparseMatrix(i = i, j = j, x = x, dims = c(n, n), index1 = FALSE, repr = "C")

## ----- Correctness ------------------------------------------------------------
set.seed(3)
mk <- function(n, k) {  # upper-triangular pattern in row-major order, as C writes it
  i <- c(0:(n - 1), sample.int(n, k, TRUE) - 1L); j <- c(0:(n - 1), sample.int(n, k, TRUE) - 1L)
  lo <- pmin(i, j); hi <- pmax(i, j); d <- !duplicated(cbind(lo, hi))
  o <- order(lo[d], hi[d]); list(i = as.integer(lo[d][o]), j = as.integer(hi[d][o]))
}
p <- mk(500, 3000)
x <- rnorm(length(p$i)); x[sample.int(length(x), 50)] <- 0; x[3] <- NA; x[7] <- NaN; x[9] <- Inf
t1 <- tmpl_fn(p$i, p$j, 500)
cat("explicit zeros/NA/NaN identical:", identical(old_fn(p$i, p$j, x, 500), fill_fn(t1, p$i, p$j, x)), "\n")
## Lower-triangular input and random order
o <- sample.int(length(p$i))
t2 <- tmpl_fn(p$j[o], p$i[o], 500)
cat("lower, shuffled identical:", identical(old_fn(p$j[o], p$i[o], x[o], 500), fill_fn(t2, p$j[o], p$i[o], x[o])), "\n")
## Duplicated pairs fall back
i <- c(p$i, p$i[1:5]); j <- c(p$j, p$j[1:5]); xd <- c(x, 1:5)
t3 <- tmpl_fn(i, j, 500)
cat("duplicates fall back:", is.null(t3$P), identical(old_fn(i, j, xd, 500), fill_fn(t3, i, j, xd)), "\n")
## Empty pattern (prior_nz = 0) and n = 1
t4 <- tmpl_fn(integer(0), integer(0), 10)
cat("empty identical:", identical(old_fn(integer(0), integer(0), numeric(0), 10), fill_fn(t4, integer(0), integer(0), numeric(0))), "\n")
t5 <- tmpl_fn(0L, 0L, 1)
cat("n=1 identical:", identical(old_fn(0L, 0L, 2.5, 1), fill_fn(t5, 0L, 0L, 2.5)), "\n")
## Is configs$i really NULL (dead transpose branch)?
cfg <- list(.preopt = TRUE, lite = FALSE, mpred = 0L, npred = 1L, mnpred = 1L, Npred = 1L, n = 1L, nz = 1L,
  prior_nz = 1L, ntheta = 1L, nconfig = 1L, constr = NULL, offsets = 0, contents = list(), A = 1, pA = 1, config = list())
cat("configs$i:", is.null(cfg$i), " configs$iprior:", is.null(cfg$iprior), "\n")

## ----- Synthetic timing: 3 matrices per config ---------------------------------
for (s in list(c(5000, 1.5e5, 15), c(2e4, 2e5, 30), c(1e5, 1e6, 30))) {
  n <- s[1]; p <- mk(n, s[2]); nconf <- s[3]
  xs <- replicate(3, rnorm(length(p$i)), simplify = FALSE)
  old_loop <- function() for (k in 1:nconf) for (r in 1:3) old_fn(c(p$i, c()), c(p$j, c()), c(xs[[r]], c()), n)
  new_loop <- function() {
    tp <- tmpl_fn(p$i, p$j, n)
    for (k in 1:nconf) for (r in 1:3) fill_fn(tp, c(p$i, c()), c(p$j, c()), c(xs[[r]], c()))
  }
  t_old <- med(old_loop(), 3); t_new <- med(new_loop(), 3)
  cat(sprintf("n=%6d nz=%7d nconfig=%2d: old %.3f s new %.3f s ratio %.1fx\n", n, length(p$i), nconf, t_old, t_new, t_old / t_new))
}

## ----- Real fit: inla.collect.misc on fitB --------------------------------------
e1 <- load_repo()
e2 <- load_repo()
pe <- new.env(); sys.source(patched, envir = pe)
swap(e2, "inla.collect.misc", pe$inla.collect.misc)
swap(e2, "inla.sparse.template", tmpl_fn)
swap(e2, "inla.sparse.fill", fill_fn)
m1 <- e1$inla.collect.misc(rdB); m2 <- e2$inla.collect.misc(rdB)
m1$to.theta <- m1$from.theta <- m2$to.theta <- m2$from.theta <- NULL
cat("collect.misc identical:", identical(m1, m2), "\n")
cat("fitB configs: n =", m1$configs$n, " nz =", m1$configs$nz, " prior_nz =", m1$configs$prior_nz,
  " nconfig =", m1$configs$nconfig, " Npred =", m1$configs$Npred, "\n")
t1 <- med(e1$inla.collect.misc(rdB), 5); t2 <- med(e2$inla.collect.misc(rdB), 5)
cat(sprintf("collect.misc fitB: old %.3f s new %.3f s ratio %.2fx (saving %.3f s)\n", t1, t2, t1 / t2, t1 - t2))
## Does the Q from the template still work with inla.qsample / posterior.sample machinery?
Q <- m2$configs$config[[1]]$Q
cat("Q class:", class(Q), " triangular upper:", all(Q@i <= rep(seq_len(ncol(Q)) - 1L, diff(Q@p))), "\n")
