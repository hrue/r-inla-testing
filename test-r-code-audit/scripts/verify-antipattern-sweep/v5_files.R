source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/antipattern-sweep/load_repo.R")
e <- compile_env(load_repo())
p <- new.env(parent = e)
src <- readLines("/private/tmp/claude-501/s/600391098748/scratchpad/audit/antipattern-sweep/bench_graph_files.R")
a <- grep("^p\\$inla.graph.parse.records", src); b <- grep("^p <- compile_env", src)
eval(parse(text = src[a:b]))
lattice <- function(nr, nc) { N <- nr * nc; id <- matrix(1:N, nr, nc); i <- c(id[-nr, ], id[, -nc]); j <- c(id[-1, ], id[, -1]); sparseMatrix(i = c(i, j), j = c(j, i), x = 1, dims = c(N, N)) }
for (side in c(55, 100, 200)) {
  Q <- lattice(side, side)
  fa <- e$inla.write.graph(Q, filename = tempfile(), mode = "ascii"); fb <- e$inla.write.graph(Q, filename = tempfile())
  ta1 <- system.time(g1 <- e$inla.read.graph(fa))[[3]]; ta2 <- system.time(g2 <- p$read.ascii(fa))[[3]]
  tb1 <- system.time(h1 <- e$inla.read.graph(fb))[[3]]; tb2 <- system.time(h2 <- p$read.binary(fb))[[3]]
  cat(sprintf("n=%d ascii old %.3f new %.3f ident %s | binary old %.3f new %.3f ident %s\n", nrow(Q), ta1, ta2, identical(g1, g2), tb1, tb2, identical(h1, h2)))
}
## isolated nodes + zero-based + comment + trailing spaces + CRLF
fz <- tempfile(); writeLines(c("5", "0 1 1", "1 1 0 ", "2 0", "3 1 4 # c", "4 1 3"), fz, sep = "\r\n")
g1 <- tryCatch(e$inla.read.graph(fz), error = conditionMessage); g2 <- tryCatch(p$read.ascii(fz), error = conditionMessage)
cat("zero-based CRLF identical:", identical(g1, g2), "\n")
fi <- tempfile(); writeLines(c("6", "1 1 2", "2 1 1", "3 0", "4 0", "5 1 6", "6 1 5"), fi)
g1 <- e$inla.read.graph(fi); g2 <- p$read.ascii(fi); cat("isolated identical:", identical(g1, g2), "\n"); str(g1$nbs[3:4]); str(g2$nbs[3:4])
