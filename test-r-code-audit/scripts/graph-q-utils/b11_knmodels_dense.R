## inla.knmodels builds M2/M3 with dense kronecker() and then dense
## (space*time) x (space*time) lincomb weight matrices for types 2c..4d
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/graph-q-utils/common.R")
st <- function(expr) system.time(expr, gcFirst = FALSE)[["elapsed"]]
for (sz in list(c(100, 10), c(300, 15))) {
  ns <- sz[1]; nt <- sz[2]; nst <- ns * nt
  space <- rep(seq_len(ns), nt); time <- rep(seq_len(nt), each = ns)
  st2 <- ifelse(time == 1, NA, seq_len(nst) - cumsum(time == 1)); id2 <- which(!is.na(st2))
  t0 <- st({
    M2 <- kronecker(matrix(1 / nt, 1, nt), diag(ns))
    W0 <- Diagonal(nst)[, id2] - M2[space, id2]
    W0 <- INLA::inla.as.dgTMatrix(W0)
  })
  t1 <- st({
    M2s <- kronecker(Matrix(1 / nt, 1, nt, sparse = TRUE), Diagonal(ns))
    W1 <- Diagonal(nst)[, id2] - M2s[space, id2]
    W1 <- INLA::inla.as.dgTMatrix(W1)
  })
  same <- isTRUE(all.equal(as(W0, "CsparseMatrix"), as(W1, "CsparseMatrix")))
  cat(sprintf("ns=%d nt=%d: dense M2 path %.2f s (object %s), sparse M2 path %.3f s; same weights: %s; nnz %d\n",
              ns, nt, t0, format(object.size(M2[space, id2]), units = "MB"), t1, same, length(W1@x)))
}
