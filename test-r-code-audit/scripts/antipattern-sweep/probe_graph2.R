suppressMessages(library(INLA))
library(Matrix)
R <- "/Users/haziqj/GitHub/r-inla/.claude/worktrees/r-inla-speed-audit-42a1c5/rinla/R/"
e <- new.env(parent = asNamespace("INLA"))
sys.source(paste0(R, "read.graph.R"), envir = e)
for (np in c(2500, 5000, 10000)) {
  n <- 2 * np
  i <- seq(1, n, by = 2); j <- i + 1
  Q <- sparseMatrix(i = c(i, j), j = c(j, i), x = 1, dims = c(n, n))
  cat("pairs graph n =", n, " ncc =", np, "\n")
  print(system.time(g <- e$inla.read.graph(Q)))
}
