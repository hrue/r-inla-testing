source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/graph-q-utils/common.R")
e <- load_repo("read.graph.R")
for (nn in c(100, 316)) {
  for (drop in c(0.3, 0.6)) {
    A <- grid_adj(nn, nn, drop = drop)
    t.read <- tm(g <- e$inla.read.graph(A))
    g0 <- g; g0$cc <- NULL
    Rprof(tf <- tempfile(), interval = 0.005)
    t.cc <- tm(e$inla.add.graph.cc(g0))
    Rprof(NULL)
    cat("n =", nrow(A), "drop =", drop, " ncc =", g$cc$n, " (size>1:", sum(lengths(g$cc$nodes) > 1), ")",
        " read.graph:", t.read, "s, add.graph.cc:", t.cc, "s\n")
    print(head(summaryRprof(tf)$by.total, 6))
  }
}
