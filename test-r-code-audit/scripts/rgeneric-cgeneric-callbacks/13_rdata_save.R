################################################################################
#
# The rgeneric model is written with save(..., compress = TRUE) on every
# inla() call (sections.R:949) and load()ed by the embedded R. Time both
# directions for a model environment that carries SPDE-sized matrices.
#
################################################################################

## ----- Configuration ----------------------------------------------------------
source("helpers.R")
args <- commandArgs(trailingOnly = TRUE)
m <- if (length(args)) as.integer(args[1]) else 300L
d <- bandSparse(m, k = c(-1, 0, 1), diagonals = list(rep(-1, m - 1), rep(2, m), rep(-1, m - 1)))
I <- Diagonal(m)
G <- as(as(kronecker(I, d) + kronecker(d, I), "generalMatrix"), "CsparseMatrix")
GG <- as(as(G %*% G, "generalMatrix"), "CsparseMatrix")
C <- Diagonal(m * m)
A <- G  # stand-in for a projector matrix
model <- inla.rgeneric.define(inla.rgeneric.ar1.model, n = m * m, C = C, G = G, GG = GG, A = A,
  locs = matrix(runif(2 * m * m), ncol = 2))
.inla.rgeneric.model.idx <- model$f$rgeneric
sz <- as.numeric(object.size(environment(model$f$rgeneric$definition)))

tdir <- tempfile()
dir.create(tdir)
f_gz <- file.path(tdir, "gz")
f_raw <- file.path(tdir, "raw")
t_save <- function(f, compress) system.time(save(.inla.rgeneric.model.idx, file = f, ascii = FALSE, compress = compress))[["elapsed"]]
t_load <- function(f) system.time(load(f, envir = new.env()))[["elapsed"]]
s_gz <- median(replicate(3, t_save(f_gz, TRUE)))
s_raw <- median(replicate(3, t_save(f_raw, FALSE)))
l_gz <- median(replicate(3, t_load(f_gz)))
l_raw <- median(replicate(3, t_load(f_raw)))
cat(sprintf("model env %.1f MB in memory; file %.1f MB (gzip) vs %.1f MB (none)\n", sz / 2^20, file.size(f_gz) / 2^20, file.size(f_raw) / 2^20))
cat(sprintf("save: gzip %.3f s, none %.3f s (%.1fx)\nload: gzip %.3f s, none %.3f s (%.1fx)\nsave+load: %.3f s -> %.3f s\n",
  s_gz, s_raw, s_gz / s_raw, l_gz, l_raw, l_gz / l_raw, s_gz + l_gz, s_raw + l_raw))
e1 <- new.env(); load(f_gz, envir = e1)
e2 <- new.env(); load(f_raw, envir = e2)
cat("loaded objects identical:", identical(e1$.inla.rgeneric.model.idx$definition("Q", c(0, 1)), e2$.inla.rgeneric.model.idx$definition("Q", c(0, 1))), "\n")
