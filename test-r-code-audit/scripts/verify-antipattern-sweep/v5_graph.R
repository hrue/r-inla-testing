source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/antipattern-sweep/load_repo.R")
e <- load_repo(); compile_env(e)
ns <- asNamespace("INLA")
cat("installed read.graph identical to repo:", identical(deparse(ns$inla.read.graph), deparse(e$inla.read.graph)),
    identical(deparse(ns$inla.add.graph.cc), deparse(e$inla.add.graph.cc)), identical(deparse(ns$inla.write.graph), deparse(e$inla.write.graph)), "\n")
lattice <- function(nr, nc) {
  N <- nr * nc; id <- matrix(1:N, nr, nc)
  i <- c(id[-nr, ], id[, -nc]); j <- c(id[-1, ], id[, -1])
  Q <- sparseMatrix(i = c(i, j), j = c(j, i), x = -1, dims = c(N, N))
  diag(Q) <- -rowSums(Q); Q
}
new_m2g <- function(Q) {
  n <- dim(Q)[1]
  Q <- inla.as.dgTMatrix(Q)
  diag(Q) <- 1
  Q <- inla.as.sparse(Q)
  keep <- Q@x != 0 & Q@i != Q@j
  ii <- Q@i[keep] + 1L; jj <- Q@j[keep] + 1L
  o <- order(ii, method = "radix")
  cnt <- tabulate(ii, n)
  nbs <- unname(split(jj[o], factor(ii[o], levels = seq_len(n))))
  nbs[cnt == 0L] <- list(numeric())
  g <- list(n = n, nnbs = as.numeric(cnt), nbs = nbs, graph.file = NA)
  class(g) <- "inla.graph"
  new_cc(g)
}
new_cc <- function(graph) {
  n <- graph$n; nbs <- graph$nbs
  s <- integer(n); k <- 0L
  for (i in seq_len(n)) {
    if (s[i] == 0L) {
      k <- k + 1L; s[i] <- k; frontier <- i
      repeat {
        nb <- unlist(nbs[frontier], use.names = FALSE)
        nb <- nb[s[nb] == 0L]
        if (!length(nb)) break
        nb <- unique(nb); s[nb] <- k; frontier <- nb
      }
    }
  }
  cc <- list(id = s, n = k)
  cc$nodes <- unname(split(seq_len(n), factor(s, levels = seq_len(k))))
  single <- lengths(cc$nodes) == 1L
  s2 <- s; s2[single[s]] <- NA
  cc$mean <- factor(s2, exclude = NA)
  graph$cc <- cc
  graph
}
new_write_bin <- function(graph, filename) {
  n <- graph$n; nnbs <- as.integer(graph$nnbs); nbs <- graph$nbs
  stopifnot(all(lengths(nbs) == nnbs))
  blk <- 2L + nnbs; h1 <- cumsum(c(1L, blk[-n]))
  out <- integer(sum(blk)); out[h1] <- seq_len(n); out[h1 + 1L] <- nnbs
  out[-c(h1, h1 + 1L)] <- as.integer(unlist(nbs))
  fd <- file(filename, "wb"); writeBin(as.integer(c(-1L, n)), fd); writeBin(out, fd); close(fd)
  filename
}
norm_empty <- function(g) { g$nbs <- lapply(g$nbs, function(x) if (length(x)) x else numeric()); g }
cases <- list(
  lat100 = lattice(100, 100), lat200 = lattice(200, 200), lat300 = lattice(300, 300),
  pairs = { m <- 10000; i <- seq(1, 2 * m, 2); sparseMatrix(i = c(i, i + 1, 1:(2*m)), j = c(i + 1, i, 1:(2*m)), x = 1) },
  rand_iso = { set.seed(3); N <- 20000; i <- sample(N, 4000, TRUE); j <- sample(N, 4000, TRUE); keep <- i != j
    Q <- sparseMatrix(i = c(i[keep], j[keep], 1:N), j = c(j[keep], i[keep], 1:N), x = 1, dims = c(N, N)); Q <- as(Q, "TsparseMatrix"); Q@x[which(Q@i != Q@j)[1:2]] <- 0; Q }
)
for (nm in names(cases)) {
  Q <- cases[[nm]]
  t1 <- system.time(g1 <- e$inla.read.graph(Q))[[3]]
  t2 <- system.time(g2 <- new_m2g(Q))[[3]]
  idn <- identical(g1, g2); idn2 <- identical(norm_empty(g1), norm_empty(g2))
  f1 <- tempfile(); f2 <- tempfile()
  t3 <- system.time(e$inla.write.graph(g1, filename = f1))[[3]]
  t4 <- system.time(new_write_bin(g2, f2))[[3]]
  md <- identical(unname(tools::md5sum(f1)), unname(tools::md5sum(f2)))
  cat(sprintf("%-8s n=%6d ncc=%5d m2g+cc old %.3f new %.3f (x%.0f) ident=%s identNorm=%s | write old %.3f new %.3f md5=%s\n",
    nm, g1$n, g1$cc$n, t1, t2, t1 / t2, idn, idn2, t3, t4, md))
}
