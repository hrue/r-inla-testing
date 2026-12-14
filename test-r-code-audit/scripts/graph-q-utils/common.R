## Common helpers: load repository versions of functions into a scratch env
suppressPackageStartupMessages({
  library(INLA)
  library(Matrix)
})
inla.setOption(num.threads = "2:1")
repo <- "/Users/haziqj/GitHub/r-inla/.claude/worktrees/r-inla-speed-audit-42a1c5/rinla/R"
load_repo <- function(files) {
  e <- new.env(parent = asNamespace("INLA"))
  for (f in files) sys.source(file.path(repo, f), envir = e)
  e
}
## rook-adjacency on an nr x nc grid as symmetric sparse matrix, with an
## optional random deletion of edges to create several components
grid_adj <- function(nr, nc, drop = 0, seed = 1) {
  set.seed(seed)
  id <- matrix(seq_len(nr * nc), nr, nc)
  i <- c(id[-nr, ], id[, -nc])
  j <- c(id[-1, ], id[, -1])
  if (drop > 0) {
    keep <- runif(length(i)) > drop
    i <- i[keep]; j <- j[keep]
  }
  A <- sparseMatrix(i = c(i, j), j = c(j, i), x = 1, dims = c(nr * nc, nr * nc))
  A
}
tm <- function(expr, reps = 1) {
  expr <- substitute(expr)
  pf <- parent.frame()
  t <- numeric(reps)
  for (r in seq_len(reps)) {
    gc(FALSE)
    t[r] <- system.time(eval(expr, pf))[["elapsed"]]
  }
  min(t)
}
