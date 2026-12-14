## (a) inla.sparse.dim converts the whole matrix to dgTMatrix just to return dim()
## (b) inla.sparse.get scans all triplets per row: O(nnz) per call, so
##     inla.make.lincombs(<sparse matrix>) is O(nrow * nnz)
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/graph-q-utils/common.R")
old <- load_repo(c("sm.R", "lincomb.R"))
st <- function(expr) system.time(expr, gcFirst = FALSE)[["elapsed"]]
new.sparse.dim <- function(A) {
    if (!is.character(A) && !is.list(A) && length(dim(A)) == 2L) {
        return(dim(A))
    }
    return(old$inla.sparse.dim(A))
}
set.seed(1)
for (m in c(2e5, 1e6)) {
  nv <- 1e4
  A <- sparseMatrix(i = rep(seq_len(m), each = 3), j = sample.int(nv, 3 * m, TRUE), x = runif(3 * m), dims = c(m, nv))
  d0 <- old$inla.sparse.dim(A); d1 <- new.sparse.dim(A)
  t0 <- min(replicate(3, st(old$inla.sparse.dim(A))))
  t1 <- min(replicate(3, st(new.sparse.dim(A))))
  stopifnot(identical(d0, d1))
  cat(sprintf("inla.sparse.dim(A %d x %d, dgCMatrix): old %.3f s, new %.6f s\n", m, nv, t0, t1))
}
## (b) inla.make.lincombs with a sparse weight matrix
new.make.lincombs.rows <- function(M) {
  ## the per-row (idx, weight) lists that inla.sparse.get would return, split once
  M <- inla.as.dgTMatrix(M)
  r <- factor(M@i + 1L, levels = seq_len(nrow(M)))
  list(j = split(M@j + 1L, r), x = split(M@x, r))
}
for (nlc in c(2000, 10000)) {
  M <- sparseMatrix(i = rep(seq_len(nlc), each = 10), j = sample.int(5000, 10 * nlc, TRUE), x = 1, dims = c(nlc, 5000))
  M <- inla.as.dgTMatrix(M)
  t0 <- st(lc0 <- old$inla.make.lincombs(u = M))
  t.get <- st(for (k in seq_len(nlc)) old$inla.sparse.get(M, row = k))
  t1 <- st(rows <- new.make.lincombs.rows(M))
  ## same (idx, weight) per row
  ok <- all(vapply(seq_len(nlc), function(k) identical(lc0[[k]][[1]]$u$idx, as.numeric(rows$j[[k]])) &&
                                                identical(lc0[[k]][[1]]$u$weight, rows$x[[k]]), TRUE))
  cat(sprintf("inla.make.lincombs(u = %d x 5000 sparse, nnz %d): total %.2f s, of which inla.sparse.get loop %.2f s; split-once %.3f s; same idx/weight: %s\n",
              nlc, length(M@x), t0, t.get, t1, ok))
}
