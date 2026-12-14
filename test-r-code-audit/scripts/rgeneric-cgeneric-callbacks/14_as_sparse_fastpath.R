## inla.as.sparse(): cost of the four-step S4 coercion chain versus a fast path
## for inputs that are already dgCMatrix / dgTMatrix (identical results).
source("helpers.R")
e <- new.env(parent = asNamespace("INLA"))
sys.source(file.path(repo, "sm.R"), envir = e)
fast_as_sparse <- function(A) {
  if (inherits(A, "dgCMatrix")) {
    return(as(A, "TsparseMatrix"))
  }
  if (inherits(A, "dgTMatrix")) {
    return(as(as(A, "CsparseMatrix"), "TsparseMatrix"))
  }
  e$inla.as.sparse(A)
}
mk <- function(m) {
  d <- bandSparse(m, k = c(-1, 0, 1), diagonals = list(rep(-1, m - 1), rep(2, m), rep(-1, m - 1)))
  I <- Diagonal(m)
  as(as(kronecker(I, d) + kronecker(d, I), "generalMatrix"), "CsparseMatrix")
}
for (m in c(10L, 30L, 200L)) {
  A <- mk(m)
  AT <- as(A, "TsparseMatrix")
  stopifnot(identical(e$inla.as.sparse(A), fast_as_sparse(A)), identical(e$inla.as.sparse(AT), fast_as_sparse(AT)))
  tm <- mb(dgC_current = e$inla.as.sparse(A), dgC_fast = fast_as_sparse(A),
    dgT_current = e$inla.as.sparse(AT), dgT_fast = fast_as_sparse(AT), times = 200)
  cat(sprintf("\nn = %d, nnz = %d\n", m * m, length(A@x)))
  print(tm, row.names = FALSE)
}
