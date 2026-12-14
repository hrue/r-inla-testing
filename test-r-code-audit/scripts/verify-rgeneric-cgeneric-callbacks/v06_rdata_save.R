## ----- Configuration ----------------------------------------------------------
suppressPackageStartupMessages({
  library(INLA)
  library(Matrix)
})
tdir <- file.path(getwd(), "tmp_save")
dir.create(tdir, showWarnings = FALSE)
lattice_fem <- function(m) {
  d <- bandSparse(m, k = c(-1, 0, 1), diagonals = list(rep(-1, m - 1), rep(2, m), rep(-1, m - 1)))
  I <- Diagonal(m)
  G <- as(as(kronecker(I, d) + kronecker(d, I), "generalMatrix"), "CsparseMatrix")
  list(C = as(as(Diagonal(m * m, runif(m * m)), "generalMatrix"), "CsparseMatrix"), G = G,
    GG = as(as(G %*% G, "generalMatrix"), "CsparseMatrix"))
}
spde_model <- function(cmd, theta = NULL) NULL
med <- function(expr, k = 3) { ex <- substitute(expr); pf <- parent.frame(); median(vapply(seq_len(k), function(i) system.time(eval(ex, pf))[[3]], 0)) }
for (m in c(100L, 200L, 300L)) {
  n <- m * m
  fem <- lattice_fem(m)
  nobs <- n %/% 2
  A <- sparseMatrix(i = rep(seq_len(nobs), each = 3), j = sample.int(n, 3 * nobs, TRUE), x = runif(3 * nobs), dims = c(nobs, n))
  loc <- matrix(runif(2 * n), n, 2)
  model <- inla.rgeneric.define(spde_model, n = n, C = fem$C, G = fem$G, GG = fem$GG, A = A, loc = loc)
  nm <- ".inla.rgeneric.model.1"
  assign(nm, model$f$rgeneric)
  f1 <- file.path(tdir, "gz.RData"); f0 <- file.path(tdir, "raw.RData"); f2 <- file.path(tdir, "gz1.RData")
  ## current code path: save(<name>, ..., compress = TRUE) via parse/eval
  t_gz <- med(eval(parse(text = paste0("save(", nm, ", file = \"", f1, "\", ascii = FALSE, compress = TRUE)"))))
  t_raw <- med(save(list = nm, file = f0, ascii = FALSE, compress = FALSE))
  t_gz1 <- med(save(list = nm, file = f2, ascii = FALSE, compress = TRUE, compression_level = 1))
  l_gz <- med({ ee <- new.env(); load(f1, ee) })
  l_raw <- med({ ee <- new.env(); load(f0, ee) })
  l_gz1 <- med({ ee <- new.env(); load(f2, ee) })
  e1 <- new.env(); load(f1, e1); e0 <- new.env(); load(f0, e0)
  same <- identical(as.list(environment(e1[[nm]]$definition)), as.list(environment(e0[[nm]]$definition)))
  cat(sprintf("n=%6d size gz %5.1f MB raw %5.1f MB gz1 %5.1f MB | save gz %.3f raw %.3f gz1 %.3f | load gz %.3f raw %.3f gz1 %.3f | same %s\n",
    n, file.size(f1) / 2^20, file.size(f0) / 2^20, file.size(f2) / 2^20, t_gz, t_raw, t_gz1, l_gz, l_raw, l_gz1, same))
}
