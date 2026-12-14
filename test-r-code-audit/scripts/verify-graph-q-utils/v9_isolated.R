## read.graph(matrix) with many isolated nodes: g$nbs[[i]] <- NULL deletes list elements
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/verify-graph-q-utils/common.R")
old <- load_repo(c("read.graph.R"))
new <- load_repo(c("read.graph.R"), extra = file.path(aud, "new_graph.R"))
for (cfg in list(c(100, 0), c(100, 1000), c(316, 0), c(316, 5000), c(316, 20000))) {
  A <- islands(1, cfg[1], cfg[2])
  t0 <- el(g0 <- old$inla.read.graph(A)); t1 <- el(g1 <- new$inla.read.graph(A))
  cat(sprintf("grid %dx%d + %d isolated (n=%d): old %.2f s new %.3f s\n", cfg[1], cfg[1], cfg[2], nrow(A), t0, t1))
}
