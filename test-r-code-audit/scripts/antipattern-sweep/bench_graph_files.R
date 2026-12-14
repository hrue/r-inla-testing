## Benchmark: reading graph files (binary, as written by inla.write.graph and by
## the inla program for control.compute = list(graph = TRUE), and ascii)
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/antipattern-sweep/bench_graph.R", echo = FALSE)

## ----- Proposed record parser shared by both readers ---------------------------
p$inla.graph.parse.records <- function(s, offset = 0L) {
    ## s = c(n, i1, nnb1, nbs1..., i2, nnb2, nbs2..., ...)
    n <- s[1L]
    pos <- integer(n)
    k <- 2L
    for (r in seq_len(n)) {  # only the record heads need a scalar walk
        pos[r] <- k
        k <- k + 2L + s[k + 1L]
    }
    idx <- s[pos] + offset
    if (any(idx == 0L)) return(NULL)  # zero-based graph: caller retries with offset = 1
    stopifnot(all(idx >= 1L & idx <= n), k - 1L == length(s))
    nn <- s[pos + 1L]
    tot <- sum(nn)
    first <- rep.int(pos + 2L, nn)
    within <- seq_len(tot) - rep.int(cumsum(c(0L, nn[-n])), nn) - 1L
    vals <- s[first + within] + offset
    g <- list(n = n, nnbs = numeric(n), nbs = rep(list(numeric()), n))
    g$nnbs[idx] <- nn
    has <- which(nn > 0L)
    g$nbs[idx[has]] <- unname(split(vals, factor(rep.int(seq_len(n), nn), levels = has)))
    class(g) <- "inla.graph"
    inla.add.graph.cc(g)
}
p$read.binary <- function(filename) {
    fp <- gzfile(filename, "rb"); s <- as.integer(readBin(fp, integer(), n = 1L)); close(fp)
    if (length(s) == 0L || s[1L] != inla.graph.binary.file.magic()) return(NULL)
    n.try <- 2^12
    repeat { fp <- gzfile(filename, "rb"); s <- as.integer(readBin(fp, integer(), n = n.try)); close(fp)
             if (length(s) < n.try) break else n.try <- n.try * 4L }
    s <- s[-1L]
    g <- inla.graph.parse.records(s, 0L)
    if (is.null(g)) g <- inla.graph.parse.records(s, 1L)
    g
}
p$read.ascii <- function(filename) {
    s <- readLines(filename)
    s <- as.integer(unlist(strsplit(gsub("#.*$", "", s), "[ \t]+")))
    s <- s[!is.na(s)]
    g <- inla.graph.parse.records(s, 0L)
    if (is.null(g)) g <- inla.graph.parse.records(s, 1L)
    g
}
for (nm in c("inla.graph.parse.records", "read.binary", "read.ascii")) environment(p[[nm]]) <- p
p <- compile_env(p)

res <- data.frame()
for (nn in c(200, 450)) {
  Q <- lattice_adj(nn, nn)
  fb <- e$inla.write.graph(Q, filename = tempfile()); fa <- e$inla.write.graph(Q, filename = tempfile(), mode = "ascii")
  tb1 <- system.time(gb1 <- e$inla.read.graph(fb))[["elapsed"]]; tb2 <- system.time(gb2 <- p$read.binary(fb))[["elapsed"]]
  ta1 <- system.time(ga1 <- e$inla.read.graph(fa))[["elapsed"]]; ta2 <- system.time(ga2 <- p$read.ascii(fa))[["elapsed"]]
  stopifnot(identical(gb1, gb2), identical(ga1, ga2))
  res <- rbind(res, data.frame(n = nrow(Q), binary_cur = tb1, binary_new = tb2, binary_x = round(tb1 / tb2, 1),
                               ascii_cur = ta1, ascii_new = ta2, ascii_x = round(ta1 / ta2, 1)))
}
## zero-based ascii graph and isolated nodes
fz <- tempfile(); writeLines(c("4", "0 1 1", "1 1 0", "2 0", "3 0  # comment"), fz)
stopifnot(identical(e$inla.read.graph(fz), p$read.ascii(fz)))
print(res)
