source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/antipattern-sweep/load_repo.R")
e <- compile_env(load_repo())
lattice_adj <- function(nr, nc) {
  n <- nr * nc; id <- matrix(seq_len(n), nr, nc)
  i <- c(id[-nr, ], id[, -nc]); j <- c(id[-1, ], id[, -1])
  sparseMatrix(i = c(i, j), j = c(j, i), x = 1, dims = c(n, n))
}
for (nn in c(200, 450)) {
  Q <- lattice_adj(nn, nn)
  f <- e$inla.write.graph(Q, filename = tempfile())
  fa <- e$inla.write.graph(Q, filename = tempfile(), mode = "ascii")
  Rprof(pf <- tempfile(), interval = 0.005)
  tb <- system.time(g <- e$inla.read.graph(f))[["elapsed"]]
  Rprof(NULL)
  ta <- system.time(g2 <- e$inla.read.graph(fa))[["elapsed"]]
  cat(sprintf("n=%d: read binary graph file %.2f s, ascii %.2f s\n", nrow(Q), tb, ta))
  print(head(summaryRprof(pf)$by.self, 8))
}
