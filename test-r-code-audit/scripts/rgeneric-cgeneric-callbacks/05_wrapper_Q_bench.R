################################################################################
#
# Benchmark the Q and graph extraction of inla.rgeneric.wrapper(): repository
# code against proposal A (stateless) and B (pattern cache + optimized
# output). Inputs cover the classes rgeneric models return in practice.
#
################################################################################

## ----- Configuration ----------------------------------------------------------
source("helpers.R")
e <- new.env(parent = asNamespace("INLA"))
sys.source(file.path(repo, "rgeneric.R"), envir = e)
sys.source(file.path(repo, "sm.R"), envir = e)
p <- new.env(parent = asNamespace("INLA"))
sys.source("proposed_wrapper.R", envir = p)

## Repository extraction, copied from inla.rgeneric.wrapper() so that only the
## post-model part is timed
cur_Q <- function(res) {
  Q <- e$inla.as.sparse(res)
  n <- dim(Q)[1L]
  stopifnot(dim(Q)[1L] == dim(Q)[2L])
  idx <- which(Q@i <= Q@j)
  len <- length(Q@i[idx])
  as.numeric(c(n, len, Q@i[idx], Q@j[idx], Q@x[idx]))
}
cur_graph <- function(res) {
  diag(res) <- 1
  G <- e$inla.as.sparse(res)
  stopifnot(dim(G)[1L] == dim(G)[2L])
  n <- dim(G)[1L]
  idx <- which(G@i <= G@j)
  len <- length(G@i[idx])
  as.numeric(c(n, len, G@i[idx], G@j[idx]))
}

## ----- Inputs ---------------------------------------------------------------------
ar1_upper_T <- function(n, rho = 0.7, prec = 2) {
  i <- c(1L, n, 2L:(n - 1L), 1L:(n - 1L))
  j <- c(1L, n, 2L:(n - 1L), 2L:n)
  x <- prec / (1 - rho^2) * c(1, 1, rep(1 + rho^2, n - 2L), rep(-rho, n - 1L))
  sparseMatrix(i = i, j = j, x = x, repr = "T")
}
## SPDE-like full symmetric dgCMatrix on an m x m lattice (13 nnz per row)
spde_lattice <- function(m, kappa = 0.5, tau = 2) {
  d <- bandSparse(m, k = c(-1, 0, 1), diagonals = list(rep(-1, m - 1), rep(2, m), rep(-1, m - 1)))
  I <- Diagonal(m)
  G <- kronecker(I, d) + kronecker(d, I)
  Q <- tau * (kappa^4 * Diagonal(m * m) + 2 * kappa^2 * G + G %*% G)
  as(as(Q, "generalMatrix"), "CsparseMatrix")
}

cases <- list(
  ar1_dgT_upper_1e3 = ar1_upper_T(1e3),
  ar1_dgT_upper_1e4 = ar1_upper_T(1e4),
  ar1_dgT_upper_1e5 = ar1_upper_T(1e5),
  spde_dgC_full_1e4 = spde_lattice(100),
  spde_dgC_full_4e4 = spde_lattice(200),
  spde_dsC_U_4e4 = forceSymmetric(spde_lattice(200), "U"),
  spde_dsC_L_4e4 = forceSymmetric(spde_lattice(200), "L")
)

## ----- Equivalence checks -------------------------------------------------------
odd <- list(
  dgT_dups_zeros = sparseMatrix(i = c(1, 1, 2, 3, 3, 2), j = c(1, 1, 3, 3, 2, 2), x = c(1, 2, 0, 4, 5, 6), repr = "T"),
  dense = as.matrix(spde_lattice(5)),
  dtC = as(triu(spde_lattice(5)), "triangularMatrix"),
  ddi = Diagonal(7, x = 3),
  lgC = as(spde_lattice(5) != 0, "CsparseMatrix"),
  dgC_lower_only = tril(spde_lattice(5)),
  dsy = forceSymmetric(as.matrix(spde_lattice(5)))
)
for (nm in c(names(cases), names(odd))) {
  A <- if (nm %in% names(cases)) cases[[nm]] else odd[[nm]]
  q0 <- cur_Q(A)
  qa <- p$rgeneric.Q.A(A)
  g0 <- cur_graph(A)
  ga <- p$rgeneric.graph.A(A)
  ## B: graph first (as the inla program does), then Q
  key <- paste0("k_", nm)
  gb <- p$rgeneric.graph.B(A, key)
  qb <- p$rgeneric.Q.B(A, key)
  qb_ok <- if (qb[1] == -1) {
    len <- q0[2]
    identical(q0[2 + seq_len(len)], g0[2 + seq_len(len)]) &&
      identical(q0[2 + len + seq_len(len)], g0[2 + len + seq_len(len)]) &&
      identical(qb, c(-1, len, q0[2 + 2 * len + seq_len(len)]))
  } else {
    identical(qb, q0)
  }
  cat(sprintf("%-20s Q identical A: %s  graph identical A: %s  graph identical B: %s  Q B ok: %s (B format %s)\n",
    nm, identical(q0, qa), identical(g0, ga), identical(g0, gb), qb_ok, if (qb[1] == -1) "optimized" else "triplet"))
}

## ----- Timings ------------------------------------------------------------------
for (nm in names(cases)) {
  A <- cases[[nm]]
  key <- paste0("k_", nm)
  invisible(p$rgeneric.graph.B(A, key))
  invisible(p$rgeneric.Q.B(A, key))
  tm <- mb(current = cur_Q(A), A_stateless = p$rgeneric.Q.A(A), B_cached = p$rgeneric.Q.B(A, key),
    times = if (length(A@x) > 3e5) 40L else 150L)
  tm$ratio_vs_current <- round(tm$median[1] / tm$median, 2)
  cat(sprintf("\n--- %s (nnz stored %d) ---\n", nm, length(A@x)))
  print(tm, row.names = FALSE)
}
