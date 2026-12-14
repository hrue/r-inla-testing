## Benchmark: inla.scale.model / inla.scale.model.internal, current vs proposed
## (the proposed version also uses the vectorised inla.read.graph)
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/graph-q-utils/common.R")
old <- load_repo(c("read.graph.R", "scale.model.R"))
new <- load_repo(c("read.graph.R", "scale.model.R"))
sys.source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/graph-q-utils/new_graph.R", envir = new)
sys.source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/graph-q-utils/new_scale_model_env.R", envir = new)
args <- commandArgs(TRUE)
case <- args[1]
## islands: k disjoint grids of size m x m plus s isolated nodes
islands <- function(k, m, s) {
  blocks <- lapply(seq_len(k), function(b) grid_adj(m, m, seed = b))
  A <- bdiag(c(blocks, list(Matrix(0, s, s))))
  as(A, "CsparseMatrix")
}
A <- switch(case,
  "grid1e4" = grid_adj(100, 100),
  "grid1e5" = grid_adj(316, 316),
  "islands" = islands(20, 22, 50),
  "islands_big" = islands(10, 100, 200),
  "perc1e4" = grid_adj(100, 100, drop = 0.6))
Q <- Diagonal(nrow(A), rowSums(A)) - A
constr <- list(A = matrix(1, 1, nrow(Q)), e = 0)
g <- inla.read.graph(Q)
cat(sprintf("case %s: n = %d, ncc = %d, ncc(size>1) = %d\n", case, nrow(Q), g$cc$n, sum(lengths(g$cc$nodes) > 1)))
st <- function(expr) system.time(expr, gcFirst = FALSE)[["elapsed"]]
run.old <- is.na(args[2]) || args[2] != "skipold"
if (run.old) t0 <- st(r0 <- old$inla.scale.model.internal(Q, constr = constr))
t1 <- st(r1 <- new$inla.scale.model.internal(Q, constr = constr))
if (run.old) {
  C0 <- as(r0$Q, "CsparseMatrix"); C1 <- as(r1$Q, "CsparseMatrix")
  cat("class old/new:", class(r0$Q), class(r1$Q), "\n")
  cat("same pattern:", identical(C0@i, C1@i) && identical(C0@p, C1@p), "\n")
  cat("max rel diff Q:", max(abs(C0@x - C1@x) / pmax(1e-300, abs(C0@x))), "  max rel diff var:",
      max(abs(r0$var - r1$var) / abs(r0$var)), "\n")
  cat(sprintf("old %.2f s, new %.2f s, speed-up %.1fx\n", t0, t1, t0 / t1))
} else {
  cat(sprintf("new %.2f s (old skipped)\n", t1))
}
