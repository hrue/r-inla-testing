## Benchmark: inla.read.graph / inla.write.graph / inla.graph2matrix / cc
## current repository code vs proposed vectorised code
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/graph-q-utils/common.R")
old <- load_repo(c("read.graph.R", "graph.matrix.R"))
new <- load_repo(c("read.graph.R", "graph.matrix.R"))
sys.source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/graph-q-utils/new_graph.R", envir = new)

## the old matrix2graph can leave NULL (instead of numeric(0)) for some isolated nodes
norm <- function(g) {
  g$nbs <- lapply(g$nbs, function(x) if (is.null(x)) numeric() else x)
  g
}
res <- NULL
for (nn in c(100, 316)) {
  for (drop in c(0, 0.6)) {
    A <- grid_adj(nn, nn, drop = drop)
    lab <- sprintf("n=%d drop=%.1f", nrow(A), drop)
    t0 <- tm(g0 <- old$inla.read.graph(A)); t1 <- tm(g1 <- new$inla.read.graph(A), 3)
    nnull <- sum(vapply(g0$nbs, is.null, TRUE))
    stopifnot(identical(norm(g0), g1))
    res <- rbind(res, data.frame(case = lab, what = "read.graph(matrix)", old = t0, new = t1,
                                 note = paste("ncc =", g0$cc$n, "NULL nbs in old:", nnull)))
    g0n <- g0; g0n$cc <- NULL
    t0 <- tm(c0 <- old$inla.add.graph.cc(g0n)); t1 <- tm(c1 <- new$inla.add.graph.cc(g0n), 3)
    stopifnot(identical(c0, c1))
    res <- rbind(res, data.frame(case = lab, what = "add.graph.cc", old = t0, new = t1, note = ""))
    f0 <- tempfile(); f1 <- tempfile()
    t0 <- tm(old$inla.write.graph(A, filename = f0)); t1 <- tm(new$inla.write.graph(A, filename = f1), 3)
    stopifnot(identical(unname(tools::md5sum(f0)), unname(tools::md5sum(f1))))
    res <- rbind(res, data.frame(case = lab, what = "write.graph(matrix->binary)", old = t0, new = t1, note = "byte-identical"))
    t0 <- tm(old$inla.write.graph(g0, filename = f0)); t1 <- tm(new$inla.write.graph(g0, filename = f1), 3)
    stopifnot(identical(unname(tools::md5sum(f0)), unname(tools::md5sum(f1))))
    res <- rbind(res, data.frame(case = lab, what = "write.graph(graph->binary)", old = t0, new = t1, note = "byte-identical"))
    t0 <- tm(r0 <- old$inla.read.graph(f0)); t1 <- tm(r1 <- new$inla.read.graph(f0), 3)
    stopifnot(identical(r0, r1))
    res <- rbind(res, data.frame(case = lab, what = "read.graph(binary file)", old = t0, new = t1, note = ""))
    fa0 <- tempfile(); fa1 <- tempfile()
    t0 <- tm(old$inla.write.graph(g1, filename = fa0, mode = "ascii")); t1 <- tm(new$inla.write.graph(g1, filename = fa1, mode = "ascii"), 3)
    stopifnot(identical(unname(tools::md5sum(fa0)), unname(tools::md5sum(fa1))))
    res <- rbind(res, data.frame(case = lab, what = "write.graph(ascii)", old = t0, new = t1, note = "byte-identical"))
    t0 <- tm(a0 <- old$inla.read.graph(fa0)); t1 <- tm(a1 <- new$inla.read.graph(fa0), 3)
    stopifnot(identical(a0, a1))
    res <- rbind(res, data.frame(case = lab, what = "read.graph(ascii file)", old = t0, new = t1, note = ""))
    t0 <- tm(m0 <- old$inla.graph2matrix(g1)); t1 <- tm(m1 <- new$inla.graph2matrix(g1), 3)
    stopifnot(identical(m0, m1))
    res <- rbind(res, data.frame(case = lab, what = "graph2matrix(graph)", old = t0, new = t1, note = ""))
  }
}
## zero-based ascii file and a definition given inline
z <- tempfile(); cat("3\n0 1 1\n1 2 0 2\n2 1 1\n", file = z)
stopifnot(identical(old$inla.read.graph(z), new$inla.read.graph(z)))
stopifnot(identical(old$inla.read.graph(c(3, 1, "1 2 2 1 1 3", 0)), new$inla.read.graph(c(3, 1, "1 2 2 1 1 3", 0))))
stopifnot(identical(old$inla.read.graph(z, size.only = TRUE), new$inla.read.graph(z, size.only = TRUE)))
res$speedup <- round(res$old / res$new, 1)
print(res, row.names = FALSE)
