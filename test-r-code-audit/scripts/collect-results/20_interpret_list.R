## Benchmark: inla.interpret.vector.list + names + colnames<- loop (as in
## inla.collect.predictor/random/lincomb) versus vectorised constructions
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/collect-results/common.R")
source(file.path(scratch, "synth.R"))
e <- load_repo()

## current pipeline, verbatim from inla.collect.predictor (non-A case)
old_pipeline <- function(xx, n) {
  rr <- e$inla.interpret.vector.list(xx)
  names(rr) <- paste0("Predictor.", e$inla.num(1L:n))
  for (i in seq_along(rr)) colnames(rr[[i]]) <- c("x", "y")
  rr
}

## proposed: returns the list of marginals with dimnames already set
interpret_list_new <- function(xx, colnames = c("x", "y")) {
  if (is.null(xx)) return(NULL)
  len <- length(xx)
  dn <- list(NULL, colnames)
  np <- as.integer(xx[2L])
  L <- 2L * np + 2L
  regular <- FALSE
  if (len >= L && len %% L == 0L) {
    m <- len %/% L
    regular <- all(xx[seq.int(2L, by = L, length.out = m)] == np)
  }
  if (regular) {
    ## all marginals have np points: one reshape + one gather
    nps <- rep.int(np, m)
    inds <- seq.int(3L, by = L, length.out = m)
  } else {
    ## variable lengths: sequential scan for offsets (scalar loop only)
    nps <- integer(len %/% 4L); inds <- integer(len %/% 4L)
    count <- 0L; ind <- 2L
    while (ind < len) {
      count <- count + 1L
      np <- as.integer(xx[ind])
      inds[count] <- ind + 1L; nps[count] <- np
      ind <- ind + 2L * np + 2L
    }
    m <- count; nps <- nps[seq_len(m)]; inds <- inds[seq_len(m)]
  }
  ## global gather index so each marginal is contiguous in column-major order
  ## (x_1..x_np, y_1..y_np)
  ix <- sequence(nps, from = inds, by = 2L)            # x positions
  grp_start <- cumsum(c(0L, 2L * nps[-m]))             # start of each block
  ord <- integer(2L * sum(nps))
  pos_x <- sequence(nps, from = grp_start + 1L)
  pos_y <- pos_x + rep.int(nps, nps)
  ord[pos_x] <- ix
  ord[pos_y] <- ix + 1L
  v <- xx[ord]
  f <- rep.int(seq_len(m), 2L * nps)
  attr(f, "levels") <- as.character(seq_len(m)); class(f) <- "factor"
  res <- split.default(v, f)
  names(res) <- NULL
  if (regular) {
    at <- list(dim = c(np, 2L), dimnames = dn)
    res <- lapply(res, `attributes<-`, at)
  } else {
    res <- lapply(res, function(z) { dim(z) <- c(length(z) %/% 2L, 2L); dimnames(z) <- dn; z })
  }
  res
}
new_pipeline <- function(xx, n) {
  rr <- interpret_list_new(xx)
  names(rr) <- paste0("Predictor.", e$inla.num(1L:n))
  rr
}

## alternative 2: closure per marginal on the reshaped matrix (regular case)
alt_closure <- function(xx, n) {
  np <- as.integer(xx[2L]); L <- 2L * np + 2L; m <- length(xx) %/% L
  M <- matrix(xx, nrow = L)
  V <- M[c(seq.int(3L, L, by = 2L), seq.int(4L, L, by = 2L)), , drop = FALSE]
  d <- c(np, 2L); dn <- list(NULL, c("x", "y"))
  rr <- lapply(seq_len(m), function(k) { z <- V[, k]; dim(z) <- d; dimnames(z) <- dn; z })
  names(rr) <- paste0("Predictor.", e$inla.num(1L:n))
  rr
}

for (m in c(1e4, 1e5, 3e5)) {
  m <- as.integer(m)
  xx <- e$inla.read.binary.file(make_marg_file(m))
  a <- old_pipeline(xx, m); b <- new_pipeline(xx, m); c2 <- alt_closure(xx, m)
  stopifnot(identical(a, b), identical(a, c2))
  old <- tm(old_pipeline(xx, m), reps = 3)
  new <- tm(new_pipeline(xx, m), reps = 3)
  alt <- tm(alt_closure(xx, m), reps = 3)
  fmt(sprintf("m=%d split+attributes<-", m), old, new)
  fmt(sprintf("m=%d closure/col", m), old, alt)
  rm(a, b, c2, xx); invisible(gc())
}
## variable-length marginals and NaN values (general path)
f <- make_marg_file(20000L, variable = TRUE, nan_frac = 0.05, file = file.path(synth_dir, "marg_var.dat"))
xx <- e$inla.read.binary.file(f)
a <- old_pipeline(xx, 20000L); b <- new_pipeline(xx, 20000L)
stopifnot(identical(a, b))
fmt("m=2e4 variable np", tm(old_pipeline(xx, 20000L)), tm(new_pipeline(xx, 20000L)))
## single marginal and the real predictor file
xx <- e$inla.read.binary.file(file.path(rd, "random.effect0000000002/marginal-densities.dat"))
stopifnot(identical(e$inla.interpret.vector.list(xx) |> lapply(function(z) {colnames(z) <- c("x","y"); z}),
                    interpret_list_new(xx)))
xx <- c(0, 2, 1, 2, 3, 4)
stopifnot(identical(e$inla.interpret.vector.list(xx) |> lapply(function(z) {colnames(z) <- c("x","y"); z}),
                    interpret_list_new(xx)))
cat("all identical() checks passed\n")
