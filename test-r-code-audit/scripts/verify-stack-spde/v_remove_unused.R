source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/verify-stack-spde/common.R")
e <- src_env(c("stack.R", "spde.common.R", "sm.R"))
ru_new <- function(stack) {
  if (stack$effects$nrow < 2) return(stack)
  A <- as(as(as(stack$A, "dMatrix"), "generalMatrix"), "CsparseMatrix")
  keep <- colSums(abs(A)) != 0
  keep[is.na(keep)] <- TRUE
  ncol.A <- sum(keep)
  index.new <- rep(NA_integer_, length(keep))
  index.new[keep] <- seq_len(ncol.A)
  for (k in seq_along(stack$effects$index)) stack$effects$index[[k]] <- index.new[stack$effects$index[[k]]]
  if (!all(keep)) A <- A[, keep, drop = FALSE]
  A@Dimnames <- list(NULL, NULL)
  stack$A <- A
  stack$effects$data <- stack$effects$data[keep, , drop = FALSE]
  stack$effects$nrow <- ncol.A
  stack
}
mk <- function(A, df) e$inla.stack(data = list(y = seq_len(nrow(A))), A = list(A), effects = list(df), compress = FALSE, remove.unused = FALSE)
chk <- function(label, s) {
  o <- e$inla.stack.remove.unused(s); n <- ru_new(s)
  cat(sprintf("%-38s identical=%s  (A class old %s new %s)\n", label, identical(o, n), class(o$A), class(n$A)))
}
A0 <- sparseMatrix(i = c(1, 2, 2, 3), j = c(1, 1, 3, 3), x = c(1, 0, 2, 3), dims = c(3, 4))  # explicit zero, unused cols 2,4
chk("explicit zero + unused cols", mk(A0, data.frame(a = 1:4)))
chk("NA in A", mk(sparseMatrix(i = c(1, 2), j = c(1, 3), x = c(NA, 1), dims = c(2, 3)), data.frame(a = 1:3)))
chk("all zero", mk(Matrix(0, 2, 3, sparse = TRUE), data.frame(a = 1:3)))
chk("Diagonal", mk(Diagonal(4, 2), data.frame(a = 1:4)))
chk("dense matrix", mk(matrix(c(1, 0, 0, 0, 0, 2), 2, 3), data.frame(a = 1:3)))
chk("logical sparse", mk(as(Matrix(c(TRUE, FALSE, FALSE, FALSE), 2, 2, sparse = TRUE), "lMatrix"), data.frame(a = 1:2)))
A1 <- Matrix(c(1, 2, 0, 3), 2, 2, sparse = TRUE); dimnames(A1) <- list(c("r1", "r2"), c("c1", "c2"))
chk("dimnames", mk(A1, data.frame(a = 1:2)))
## Timing on realistic joined stacks
set.seed(1)
bnd <- matrix(c(0, 0, 1, 0, 1, 1, 0, 1), 4, 2, byrow = TRUE)
mesh <- fm_mesh_2d(loc.domain = bnd, max.edge = c(0.024, 0.1), offset = c(0.02, 0.1))
for (n in c(5e4, 2e5)) {
  loc <- matrix(runif(2 * n), n, 2)
  s <- e$inla.stack(data = list(y = rnorm(n)), A = list(inla.spde.make.A(mesh, loc), 1),
    effects = list(list(s = 1:mesh$n), list(x = rnorm(n))), compress = FALSE, remove.unused = FALSE)
  stopifnot(identical(e$inla.stack.remove.unused(s), ru_new(s)))
  to <- mtime(function() e$inla.stack.remove.unused(s), 5); tn <- mtime(function() ru_new(s), 5)
  cat(sprintf("n=%g A %dx%d nnz %d: remove.unused old %.0f ms new %.0f ms (%.1fx)\n", n, nrow(s$A), ncol(s$A), length(s$A@x), 1e3 * to, 1e3 * tn, to / tn))
}
## A %*% P remap vs sparseMatrix rebuild, including a cancellation to exact zero
A <- sparseMatrix(i = c(1, 1, 2), j = c(1, 2, 3), x = c(1, -1, 5), dims = c(2, 3))
index.new <- c(1L, 1L, 2L)
At <- inla.as.dgTMatrix(A)
r_old <- sparseMatrix(i = At@i + 1L, j = index.new[At@j + 1L], x = At@x, dims = c(2, 2))
P <- sparseMatrix(i = seq_along(index.new), j = index.new, x = 1, dims = c(3, 2))
r_new <- as(A, "CsparseMatrix") %*% P
cat("remap with cancellation identical:", identical(r_old, r_new), "\n"); str(r_old); str(r_new)
