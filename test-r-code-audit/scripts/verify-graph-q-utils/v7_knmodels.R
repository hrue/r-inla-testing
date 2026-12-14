## Verify finding 9: dense M2/M3 in inla.knmodels lincomb weights
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/verify-graph-q-utils/common.R")
lcenv <- load_repo(c("sm.R", "lincomb.R"))
for (sz in list(c(100, 10), c(300, 15), c(800, 10))) {
  ns <- sz[1]; nt <- sz[2]; nst <- ns * nt
  space <- rep(seq_len(ns), nt); time <- rep(seq_len(nt), each = ns)
  st2 <- ifelse(time == 1, NA, seq_len(nst) - cumsum(time == 1)); id2 <- which(!is.na(st2))
  gc(reset = TRUE)
  t0 <- el({
    M2 <- kronecker(matrix(1 / nt, 1, nt), diag(ns))
    W0 <- inla.as.dgTMatrix(Diagonal(nst)[, id2] - M2[space, id2])
  })
  mem0 <- sum(gc()[, 6])
  gc(reset = TRUE)
  t1 <- el({
    M2s <- kronecker(Matrix(1 / nt, 1, nt, sparse = TRUE), Diagonal(ns))
    W1 <- inla.as.dgTMatrix(Diagonal(nst)[, id2] - M2s[space, id2])
  })
  mem1 <- sum(gc()[, 6])
  same <- isTRUE(all.equal(as(W0, "CsparseMatrix"), as(W1, "CsparseMatrix")))
  ident <- identical(W0, W1)
  ## the make.lincombs step that follows (quadratic sparse.get)
  tl <- el(lcenv$inla.make.lincombs(st2 = W1))
  ## type 4c weights: the + 1/(st) term makes them dense regardless
  M3s <- kronecker(Diagonal(nt), Matrix(1 / ns, 1, ns, sparse = TRUE))
  W4 <- Diagonal(nst)[, id2] - M2s[space, id2] - M3s[time, id2] + 1 / nst
  cat(sprintf("s=%d t=%d: 2c weights dense-M2 %.3f s (peak %.0f MB) vs sparse-M2 %.3f s (peak %.0f MB); all.equal %s identical %s; then make.lincombs %.2f s; 4c weights class with sparse M2/M3: %s\n",
              ns, nt, t0, mem0, t1, mem1, same, ident, tl, class(W4)[1]))
  ## extraconstr: M2 sparse vs dense written the same
  cat("   M2 sparse vs dense all.equal:", isTRUE(all.equal(as.matrix(M2s), M2, check.attributes = FALSE)), "\n")
}
