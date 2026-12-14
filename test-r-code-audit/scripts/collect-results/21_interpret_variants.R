## Micro-variants for building the list of marginal matrices (regular case)
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/collect-results/common.R")
source(file.path(scratch, "synth.R"))
e <- load_repo()
m <- 100000L
xx <- e$inla.read.binary.file(make_marg_file(m))
np <- as.integer(xx[2L]); L <- 2L * np + 2L
d <- c(np, 2L); dn <- list(NULL, c("x", "y"))
base <- c(seq.int(3L, L, by = 2L), seq.int(4L, L, by = 2L))
v1 <- function() lapply(seq.int(0L, by = L, length.out = m), function(off) { z <- xx[base + off]; dim(z) <- d; dimnames(z) <- dn; z })
v2 <- function() { M <- matrix(xx, nrow = L); V <- M[base, , drop = FALSE]; rm(M)
  lapply(seq_len(m), function(k) { z <- V[, k]; dim(z) <- d; dimnames(z) <- dn; z }) }
v3 <- function() { at <- list(dim = d, dimnames = dn)
  lapply(seq.int(0L, by = L, length.out = m), function(off) `attributes<-`(xx[base + off], at)) }
v4 <- function() { dim(xx) <- c(L, m); V <- xx[base, , drop = FALSE]
  lapply(seq_len(m), function(k) { z <- V[, k]; dim(z) <- d; dimnames(z) <- dn; z }) }
nm <- function() paste0("Predictor.", e$inla.num(1L:m))
nm2 <- function() { w <- e$inla.numlen(1L:m); paste0("Predictor.", sprintf("%0*d", w, 1L:m)) }
stopifnot(identical(v1(), v2()), identical(v1(), v3()), identical(v1(), v4()), identical(nm(), nm2()))
for (f in c("v1", "v2", "v3", "v4", "nm", "nm2")) { r <- tm(get(f)(), reps = 5); cat(sprintf("%-4s %.4f s peak %4.0f MB\n", f, r[1], r[2])) }
