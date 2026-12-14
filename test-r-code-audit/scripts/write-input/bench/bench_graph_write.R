## Benchmark: graph conversion + writing used by inla.ffield.section() for
## besag/bym/bym2/besag2/... (sections.R:679-684 -> inla.write.graph -> inla.read.graph).
## Current: per-node R loops (with `[.table` S3 dispatch per node), BFS that grows
## vectors with c(), O(n * ncc) cc$nodes, and one writeBin() per node.
## Proposed: vectorised versions producing an identical inla.graph object and an
## identical binary file.
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/write-input/common.R")
e <- load_repo(c("utils.R", "sm.R", "read.graph.R"))

## ----- Proposed helpers ------------------------------------------------------
matrix2graph_new <- function(Q) {
    n <- dim(Q)
    Q <- inla.as.dgTMatrix(Q)
    if (n[1] != n[2]) stop(paste("Matrix must be a square matrix, dim(Q) =", dim(Q)))
    n <- dim(Q)[1]
    diag(Q) <- 1
    Q <- inla.as.sparse(Q)
    ord <- order(Q@i)
    qi <- Q@i[ord]; qj <- Q@j[ord] + 1L; qx <- Q@x[ord]
    stopifnot(length(unique(qi)) == ncol(Q))      # same check as length(table(Q@i)) == ncol(Q)
    hash.len <- tabulate(qi + 1L, nbins = n)
    keep <- (qx != 0.0) & (qj != qi + 1L)
    row <- qi[keep] + 1L
    nbs <- split(qj[keep], factor(row, levels = seq_len(n)))
    names(nbs) <- NULL
    ## the old loop stores numeric() (not integer(0)) for rows with only the diagonal
    nbs[hash.len <= 1L] <- list(numeric())
    g <- list(n = n, nnbs = as.numeric(lengths(nbs)), nbs = nbs, graph.file = NA)
    class(g) <- "inla.graph"
    add_cc_new(g)
}
add_cc_new <- function(graph) {
    n <- graph$n
    s <- integer(n)
    k <- 1L
    for (i in seq_len(n)) {
        if (s[i] == 0L) {
            idxs <- i
            while (length(idxs) > 0L) {
                s[idxs] <- k
                nb <- unlist(graph$nbs[idxs], use.names = FALSE)
                idxs <- unique(sort(nb[s[nb] == 0L]))
            }
            k <- k + 1L
        }
    }
    cc <- list(id = s, n = max(s), nodes = NA)
    cc$nodes <- unname(split(seq_len(n), factor(s, levels = seq_len(cc$n))))
    s[unlist(cc$nodes[lengths(cc$nodes) == 1L])] <- NA
    cc$mean <- factor(s, exclude = NA)
    graph$cc <- cc
    graph
}
write_graph_binary_new <- function(graph, filename) {
    nb <- graph$nbs
    len <- lengths(nb)
    n <- graph$n
    blk <- 2L + len
    out <- integer(sum(blk))
    start <- cumsum(c(1L, blk[-n]))
    out[start] <- seq_len(n)
    out[start + 1L] <- as.integer(graph$nnbs)
    is.nb <- rep(TRUE, length(out)); is.nb[c(start, start + 1L)] <- FALSE
    out[is.nb] <- as.integer(unlist(nb, use.names = FALSE))
    fd <- file(filename, "wb")
    writeBin(c(inla.graph.binary.file.magic(), as.integer(n)), fd)
    writeBin(out, fd)
    close(fd)
    filename
}
for (nm in c("matrix2graph_new", "add_cc_new", "write_graph_binary_new")) { fn <- get(nm); environment(fn) <- e; e[[nm]] <- fn }

grid_adj <- function(k, isolate = 0) {
    nr <- k * k; idx <- matrix(1:nr, k, k)
    ii <- c(idx[-k, ], idx[, -k]); jj <- c(idx[-1, ], idx[, -1])
    W <- sparseMatrix(i = c(ii, jj), j = c(jj, ii), x = 1, dims = c(nr, nr))
    if (isolate > 0) { iso <- sample(nr, isolate); W[iso, ] <- 0; W[, iso] <- 0; W <- drop0(W) }
    W
}
set.seed(1)
for (k in c(100, 316)) {
  for (iso in if (k > 200) c(0, 50, 5000) else c(0, 50)) {
    W <- grid_adj(k, iso)
    f0 <- tempfile(tmpdir = wd_root); f1 <- tempfile(tmpdir = wd_root)
    t0 <- system.time({ g0 <- e$inla.read.graph(W); e$inla.write.graph(g0, filename = f0) })[["elapsed"]]
    t1 <- system.time({ g1 <- e$matrix2graph_new(W); e$write_graph_binary_new(g1, f1) })[["elapsed"]]
    ## The current loop does g$nbs[[i]] <- NULL for isolated nodes, which deletes list
    ## elements and later re-extends the list with NULLs, so isolated nodes end up as an
    ## arbitrary mix of NULL and numeric(0). Normalise that before comparing objects.
    g0n <- g0; g0n$nbs[vapply(g0n$nbs, is.null, NA)] <- list(numeric())
    stopifnot(identical(g0n, g1), identical(g0[names(g0) != "nbs"], g1[names(g1) != "nbs"]))
    b0 <- readBin(f0, "raw", file.info(f0)$size); b1 <- readBin(f1, "raw", file.info(f1)$size)
    stopifnot(identical(b0, b1))
    ## writer alone
    tw0 <- system.time(e$inla.write.graph(g0, filename = f0))[["elapsed"]]
    tw1 <- system.time(e$write_graph_binary_new(g0, f1))[["elapsed"]]
    cat(sprintf("graph n=%6d (%2d isolated, %d components): read+write current %.3f s, proposed %.3f s (x%.0f); write only %.3f vs %.3f s (x%.0f); object identical (mod NULL vs numeric(0) for isolated nodes), file byte-identical\n",
                k * k, iso, g0$cc$n, t0, t1, t0 / t1, tw0, tw1, tw0 / tw1))
    unlink(c(f0, f1))
  }
}
