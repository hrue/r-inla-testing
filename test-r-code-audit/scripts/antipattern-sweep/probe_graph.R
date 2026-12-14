suppressMessages(library(INLA))
library(Matrix)
R <- "/Users/haziqj/GitHub/r-inla/.claude/worktrees/r-inla-speed-audit-42a1c5/rinla/R/"
e <- new.env(parent = asNamespace("INLA"))
sys.source(paste0(R, "read.graph.R"), envir = e)
lattice_adj <- function(nr, nc) {
  n <- nr * nc
  id <- matrix(seq_len(n), nr, nc)
  i <- c(id[-nr, ], id[, -nc]); j <- c(id[-1, ], id[, -1])
  sparseMatrix(i = c(i, j), j = c(j, i), x = 1, dims = c(n, n))
}
for (nn in c(100, 200)) {
  Q <- lattice_adj(nn, nn)
  cat("n =", nrow(Q), "\n")
  print(system.time(g <- e$inla.read.graph(Q)))
  print(system.time(f <- e$inla.write.graph(Q, filename = tempfile())))
  print(system.time(f2 <- e$inla.write.graph(g, filename = tempfile())))
  print(system.time(g2 <- e$inla.read.graph(f2)))
  Rprof(tmp <- tempfile(), interval = 0.005); g <- e$inla.read.graph(Q); Rprof(NULL)
  print(head(summaryRprof(tmp)$by.self, 8))
}
