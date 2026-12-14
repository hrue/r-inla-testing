## Shared helpers for the graph-q-utils verification scripts
suppressPackageStartupMessages({
  library(INLA)
  library(Matrix)
})
inla.setOption(num.threads = "2:1")
repo <- "/Users/haziqj/GitHub/r-inla/.claude/worktrees/r-inla-speed-audit-42a1c5/rinla/R"
aud <- "/private/tmp/claude-501/s/600391098748/scratchpad/audit/graph-q-utils"
load_repo <- function(files, extra = NULL) {
  e <- new.env(parent = asNamespace("INLA"))
  for (f in files) sys.source(file.path(repo, f), envir = e)
  for (f in extra) sys.source(f, envir = e)
  e
}
## rook adjacency on an nr x nc grid, optionally with random edge dropout
rook <- function(nr, nc, drop = 0, seed = 1) {
  set.seed(seed)
  id <- matrix(seq_len(nr * nc), nr, nc)
  i <- c(id[-nr, ], id[, -nc])
  j <- c(id[-1, ], id[, -1])
  if (drop > 0) {
    keep <- runif(length(i)) > drop
    i <- i[keep]
    j <- j[keep]
  }
  sparseMatrix(i = c(i, j), j = c(j, i), x = 1, dims = c(nr * nc, nr * nc))
}
## k disjoint m x m grids plus s isolated nodes
islands <- function(k, m, s) {
  blocks <- lapply(seq_len(k), function(b) rook(m, m))
  as(bdiag(c(blocks, list(Matrix(0, s, s, sparse = TRUE)))), "CsparseMatrix")
}
el <- function(expr) system.time(expr, gcFirst = TRUE)[["elapsed"]]
