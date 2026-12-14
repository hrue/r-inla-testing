## ----- Configuration ----------------------------------------------------------
suppressPackageStartupMessages({
  library(INLA)
  library(Matrix)
})
repo <- "/Users/haziqj/GitHub/r-inla/.claude/worktrees/r-inla-speed-audit-42a1c5/rinla/R"
e <- new.env(parent = asNamespace("INLA"))
sys.source(file.path(repo, "rgeneric.R"), envir = e)
sys.source(file.path(repo, "sm.R"), envir = e)
cat("installed wrapper == repo wrapper:",
  identical(deparse(INLA::inla.rgeneric.wrapper), deparse(e$inla.rgeneric.wrapper)), "\n")

## proposed stateless helpers (exact text of the finding)
rgeneric.as.csc <- function(A) {
  if (inherits(A, "dgCMatrix")) return(A)
  if (inherits(A, "dgTMatrix")) return(as(A, "CsparseMatrix"))
  if (inherits(A, "dsCMatrix")) return(if (A@uplo == "U") A else t(A))
  if (!inherits(A, "Matrix")) A <- as(A, "Matrix")
  as(as(as(A, "dMatrix"), "generalMatrix"), "CsparseMatrix")
}
rgeneric.upper <- function(Q) {
  n <- Q@Dim[1L]; stopifnot(n == Q@Dim[2L])
  j <- rep.int(seq.int(0L, length.out = n), diff(Q@p))
  keep <- Q@i <= j
  if (all(keep)) list(n = n, i = Q@i, j = j, x = Q@x) else {
    idx <- which(keep); list(n = n, i = Q@i[idx], j = j[idx], x = Q@x[idx]) }
}
old_Q <- function(res) {
  Q <- inla.as.sparse(res); n <- dim(Q)[1L]
  stopifnot(dim(Q)[1L] == dim(Q)[2L])
  idx <- which(Q@i <= Q@j); len <- length(Q@i[idx])
  as.numeric(c(n, len, Q@i[idx], Q@j[idx], Q@x[idx]))
}
new_Q <- function(res) {
  u <- rgeneric.upper(rgeneric.as.csc(res))
  as.numeric(c(u$n, length(u$i), u$i, u$j, u$x))
}
old_G <- function(res) {
  diag(res) <- 1
  G <- inla.as.sparse(res); stopifnot(dim(G)[1L] == dim(G)[2L]); n <- dim(G)[1L]
  idx <- which(G@i <= G@j); len <- length(G@i[idx])
  as.numeric(c(n, len, G@i[idx], G@j[idx]))
}
new_G <- function(res) {
  diag(res) <- 1
  u <- rgeneric.upper(rgeneric.as.csc(res))
  as.numeric(c(u$n, length(u$i), u$i, u$j))
}

## ----- Equivalence on many input classes -----------------------------------------
set.seed(2)
n <- 30
A <- rsparsematrix(n, n, 0.15)
S <- forceSymmetric(A + t(A))
inputs <- list(
  dgC = as(S, "generalMatrix"),
  dgC_zero = { M <- as(as(S, "generalMatrix"), "CsparseMatrix"); M@x[c(1, 5)] <- 0; M },
  dgC_NA = { M <- as(as(S, "generalMatrix"), "CsparseMatrix"); M@x[3] <- NA; M },
  dgT_dup = sparseMatrix(i = c(1, 1, 2, 3, 3, 1), j = c(1, 1, 2, 3, 1, 3), x = c(1, 2, 3, 0, 5, 5), repr = "T", dims = c(3, 3)),
  dgT_ar1 = sparseMatrix(i = c(1L, n, 2L:(n - 1L), 1L:(n - 1L)), j = c(1L, n, 2L:(n - 1L), 2L:n), x = runif(2 * n - 1), repr = "T"),
  dsC_U = S,
  dsC_L = forceSymmetric(A + t(A), uplo = "L"),
  dsC_U_zero = { M <- S; M@x[2] <- 0; M },
  dsT = as(S, "TsparseMatrix"),
  dsR = as(S, "RsparseMatrix"),
  dtC_U = triu(as(S, "generalMatrix")) |> as("triangularMatrix"),
  dtC_L = tril(as(S, "generalMatrix")) |> as("triangularMatrix"),
  dtC_unit = new("dtCMatrix", Dim = c(2L, 2L), p = c(0L, 0L, 1L), i = 0L, x = 3, uplo = "U", diag = "U"),
  ddi = Diagonal(n, 2),
  ddi_unit = Diagonal(n),
  lgC = as(S != 0, "generalMatrix"),
  ngC = as(as(as(S, "generalMatrix"), "nMatrix"), "CsparseMatrix"),
  dense = as.matrix(S),
  dense_int = { M <- matrix(0L, 4, 4); diag(M) <- 1:4; M[1, 2] <- M[2, 1] <- 7L; M },
  dsy = as(as.matrix(S), "symmetricMatrix") |> as("unpackedMatrix"),
  dge = as(as.matrix(S), "unpackedMatrix") |> as("generalMatrix"),
  one = Matrix(5, 1, 1, sparse = TRUE),
  one_dense = matrix(5),
  lower_only = tril(as(S, "generalMatrix")),
  dgR = as(as(S, "generalMatrix"), "RsparseMatrix")
)
for (nm in names(inputs)) {
  x <- inputs[[nm]]
  q <- tryCatch(identical(old_Q(x), new_Q(x)), error = function(err) paste("ERR", conditionMessage(err)))
  g <- tryCatch(identical(old_G(x), new_G(x)), error = function(err) paste("ERR", conditionMessage(err)))
  cat(sprintf("%-12s %-16s Q %s  graph %s\n", nm, class(x)[1], q, g))
}
## non-square: both must error
ns <- sparseMatrix(i = 1:2, j = 1:2, x = 1, dims = c(2, 3))
cat("nonsquare old:", inherits(try(old_Q(ns), silent = TRUE), "try-error"),
  "new:", inherits(try(new_Q(ns), silent = TRUE), "try-error"), "\n")

## ----- Timing at realistic sizes ----------------------------------------------------
lattice <- function(m) {
  d <- bandSparse(m, k = c(-1, 0, 1), diagonals = list(rep(-1, m - 1), rep(2, m), rep(-1, m - 1)))
  I <- Diagonal(m)
  G <- as(as(kronecker(I, d) + kronecker(d, I), "generalMatrix"), "CsparseMatrix")
  as(as(G %*% G, "generalMatrix"), "CsparseMatrix") + 2 * G + Diagonal(m * m)
}
ar1T <- function(n) sparseMatrix(i = c(1L, n, 2L:(n - 1L), 1L:(n - 1L)), j = c(1L, n, 2L:(n - 1L), 2L:n),
  x = c(1, 1, rep(1.81, n - 2), rep(-0.9, n - 1)), repr = "T")
cases <- list(
  ar1T_1e3 = ar1T(1e3), ar1T_1e4 = ar1T(1e4), ar1T_1e5 = ar1T(1e5),
  spde_dgC_1e4 = lattice(100), spde_dgC_4e4 = lattice(200),
  spde_dsC_U_4e4 = forceSymmetric(lattice(200), "U"),
  spde_dsC_L_4e4 = forceSymmetric(lattice(200), "L")
)
for (nm in names(cases)) {
  x <- cases[[nm]]
  stopifnot(identical(old_Q(x), new_Q(x)))
  b <- summary(microbenchmark::microbenchmark(old = old_Q(x), new = new_Q(x), times = 50), unit = "us")
  cat(sprintf("%-16s class %-10s old %8.0f us  new %8.0f us  ratio %.2f\n", nm, class(x)[1],
    b$median[1], b$median[2], b$median[1] / b$median[2]))
}
## fixed overhead of inla.as.sparse on a small dgC
small <- as(as(S, "generalMatrix"), "CsparseMatrix")
b <- summary(microbenchmark::microbenchmark(inla.as.sparse(small), as(small, "TsparseMatrix"), times = 200), unit = "us")
print(b[, c("expr", "median")])
