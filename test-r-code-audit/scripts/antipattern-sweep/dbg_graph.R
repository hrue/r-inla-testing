## Benchmark: graph pipeline (matrix -> inla.graph, connected components, binary write)
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/antipattern-sweep/load_repo.R")
e <- compile_env(load_repo())
p <- new.env(parent = e)

## ----- Proposed connected components -----------------------------------------
## Level-synchronous BFS (vectorised per frontier) and split() for the node lists.
p$inla.add.graph.cc <- function(...) {
    args <- list(...)
    if (length(args) == 0L) return(NULL)
    if (inherits(args[[1L]], "inla.graph")) graph <- args[[1L]] else graph <- inla.read.graph(...)
    cc <- list(id = NA, n = NA, nodes = NA)
    n <- graph$n
    nbs <- graph$nbs
    s <- integer(n)
    k <- 1L
    for (i in seq_len(n)) {
        if (s[i] == 0L) {
            s[i] <- k
            frontier <- i
            repeat {
                nb <- unlist(nbs[frontier], use.names = FALSE)
                nb <- nb[s[nb] == 0L]
                if (length(nb) == 0L) break
                nb <- unique(nb)
                s[nb] <- k
                frontier <- nb
            }
            k <- k + 1L
        }
    }
    cc$id <- s
    cc$n <- max(s)
    cc$nodes <- unname(split(seq_len(n), factor(s, levels = seq_len(cc$n))))
    single <- lengths(cc$nodes) == 1L
    s[single[s]] <- NA
    cc$mean <- factor(s, exclude = NA)
    graph$cc <- cc
    return(graph)
}

## ----- Proposed matrix -> graph -------------------------------------------------
p$inla.matrix2graph.internal <- function(Q, size.only = FALSE) {
    if (missing(Q)) return(NULL)
    n <- dim(Q)
    if (size.only) return(n[1L])
    Q <- inla.as.dgTMatrix(Q)
    if (n[1] != n[2]) stop(paste("Matrix must be a square matrix, dim(Q) =", dim(Q)))
    n <- dim(Q)[1]
    diag(Q) <- 1
    Q <- inla.as.sparse(Q)
    keep <- (Q@x != 0.0) & (Q@i != Q@j)
    ii <- Q@i[keep] + 1L
    jj <- Q@j[keep] + 1L
    o <- order(ii, method = "radix")  # stable, as order(Q@i) in the loop version
    cnt <- tabulate(ii, nbins = n)
    nbs <- unname(split(jj[o], factor(ii[o], levels = seq_len(n))))
    nbs[cnt == 0L] <- list(numeric())  # loop version stores numeric(0) here
    g <- list(n = n, nnbs = as.numeric(cnt), nbs = nbs, graph.file = NA)
    class(g) <- "inla.graph"
    g <- inla.add.graph.cc(g)
    return(g)
}

## ----- Proposed binary writer ---------------------------------------------------
p$inla.write.graph.binary.internal <- function(graph, filename = "graph.dat") {
    n <- graph$n
    nn <- as.integer(unlist(graph$nnbs))
    nb <- graph$nbs
    fd <- file(filename, "wb")
    writeBin(as.integer(c(inla.graph.binary.file.magic(), n)), fd)
    if (length(nb) == n && all(lengths(nb) == nn)) {
        blk <- 2L + nn
        h1 <- cumsum(c(1L, blk[-n]))
        out <- integer(sum(blk))
        out[h1] <- seq_len(n)
        out[h1 + 1L] <- nn
        out[-c(h1, h1 + 1L)] <- as.integer(unlist(nb, use.names = FALSE))
        writeBin(out, fd)
    } else {
        for (i in seq_len(n)) writeBin(as.integer(c(i, graph$nnbs[[i]], graph$nbs[[i]])), fd)
    }
    close(fd)
    return(filename)
}
for (nm in ls(p)) environment(p[[nm]]) <- p
p <- compile_env(p)

## The repository nests matrix2graph and the writer inside inla.read.graph /
## inla.write.graph, so build drop-in variants that call the proposed helpers.
mk_read <- function(env, m2g) {
  function(graph) { if (inherits(graph, "inla.graph")) graph else m2g(graph) }
}
cur_read <- function(Q) e$inla.read.graph(Q)
new_read <- function(Q) p$inla.matrix2graph.internal(Q)
cur_write <- function(Q, f) e$inla.write.graph(Q, filename = f)
new_write <- function(Q, f) p$inla.write.graph.binary.internal(new_read(Q), f)

lattice_adj <- function(nr, nc) {
  n <- nr * nc; id <- matrix(seq_len(n), nr, nc)
  i <- c(id[-nr, ], id[, -nc]); j <- c(id[-1, ], id[, -1])
  sparseMatrix(i = c(i, j), j = c(j, i), x = 1, dims = c(n, n))
}
pairs_adj <- function(n) { i <- seq(1, n, by = 2); j <- i + 1; sparseMatrix(i = c(i, j), j = c(j, i), x = 1, dims = c(n, n)) }
rand_adj <- function(n, m) {  # random symmetric graph, many isolated nodes, includes explicit zero
  i <- sample(n, m, TRUE); j <- sample(n, m, TRUE); k <- i != j
  A <- sparseMatrix(i = c(i[k], j[k]), j = c(j[k], i[k]), x = 1, dims = c(n, n)); A@x[1] <- 0; A
}
set.seed(1)
cases <- list(lattice_100x100 = lattice_adj(100, 100), lattice_200x200 = lattice_adj(200, 200),
              lattice_300x300 = lattice_adj(300, 300), pairs_20000 = pairs_adj(20000),
              random_20000_isolated = rand_adj(20000, 8000))
Q <- cases[[1]]
g1 <- cur_read(Q); g2 <- new_read(Q)
print(all.equal(g1, g2)); str(g1[c("n","nnbs")]); str(g2[c("n","nnbs")]); str(g1$nbs[1:3]); str(g2$nbs[1:3])
print(names(g1)); print(names(g2)); str(g1$cc[c("id","n")]); str(g2$cc[c("id","n")]); str(g1$cc$nodes[1:2]); str(g2$cc$nodes[1:2]); str(g1$cc$mean); str(g2$cc$mean)
for (nm in names(g1)) cat(nm, identical(g1[[nm]], g2[[nm]]), "\n")
for (nm in names(g1$cc)) cat("cc", nm, identical(g1$cc[[nm]], g2$cc[[nm]]), "\n")
print(attributes(g1)); print(attributes(g2))
print(identical(unclass(g1), unclass(g2)))
print(identical(g1, g2, attrib.as.set = FALSE)); print(identical(g1, g2, num.eq = FALSE)); 
print(identical(g1$n, g2$n)); print(identical(g1$nnbs, g2$nnbs)); print(typeof(g1$n)); print(typeof(g2$n))
x1 <- g1; x2 <- g2; x1$cc <- NULL; x2$cc <- NULL; print(identical(x1, x2))
x1$nbs <- NULL; x2$nbs <- NULL; print(identical(x1, x2)); print(dput(x1)); print(dput(x2))
