## add.graph.cc on a small-diameter (random) graph: frontier grows to O(n)
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/verify-graph-q-utils/common.R")
old <- load_repo(c("read.graph.R"))
new <- load_repo(c("read.graph.R"), extra = file.path(aud, "new_graph.R"))
for (n in c(5000, 20000)) {
  set.seed(1)
  i <- rep(seq_len(n), each = 3); j <- sample(n, 3 * n, TRUE)
  keep <- i != j
  A <- sparseMatrix(i = c(i[keep], j[keep]), j = c(j[keep], i[keep]), x = 1, dims = c(n, n))
  A@x[] <- 1
  g <- new$inla.read.graph(A); g$cc <- NULL
  t0 <- el(c0 <- old$inla.add.graph.cc(g)); t1 <- el(c1 <- new$inla.add.graph.cc(g))
  cat(sprintf("random graph n=%d: cc old %.3f s new %.3f s ratio %.0f identical %s\n", n, t0, t1, t0 / t1, identical(c0, c1)))
}
