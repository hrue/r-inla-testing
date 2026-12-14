################################################################################
#
# cgeneric R-side setup: inla.cgeneric.convert.arguments() (cgeneric.R) and
# the binary writer of the cgeneric data file (sections.R:986-1030). Compare
# the repository code with a version that writes the same bytes with fewer
# full-length copies.
#
################################################################################

## ----- Configuration ----------------------------------------------------------
source("helpers.R")
e <- new.env(parent = asNamespace("INLA"))
sys.source(file.path(repo, "cgeneric.R"), envir = e)
sys.source(file.path(repo, "sm.R"), envir = e)
environment(e$inla.cgeneric.convert.arguments) <- e
args <- commandArgs(trailingOnly = TRUE)
m <- if (length(args)) as.integer(args[1]) else 300L

## SPDE-like matrices on an m x m lattice, as dgCMatrix (what fmesher returns)
d <- bandSparse(m, k = c(-1, 0, 1), diagonals = list(rep(-1, m - 1), rep(2, m), rep(-1, m - 1)))
I <- Diagonal(m)
G <- as(as(kronecker(I, d) + kronecker(d, I), "generalMatrix"), "CsparseMatrix")
GG <- as(as(G %*% G, "generalMatrix"), "CsparseMatrix")
C <- as(as(Diagonal(m * m), "generalMatrix"), "CsparseMatrix")
B <- matrix(rnorm(1500 * 1500), 1500, 1500)
cat(sprintf("n = %d, nnz(C, G, GG) = %d, %d, %d, dense B %d x %d\n", m * m, length(C@x), length(G@x), length(GG@x), nrow(B), ncol(B)))

## ----- Repository writer (copied from sections.R) --------------------------------
write_cur <- function(data, file.data) {
  fd <- file(file.data, "wb")
  writeBin(as.integer(length(data$ints)), fd)
  for (idx in seq_along(data$ints)) {
    writeBin(as.integer(nchar(names(data$ints)[idx])), fd)
    writeBin(as.character(names(data$ints)[idx]), fd)
    writeBin(as.integer(length(data$ints[idx][[1]])), fd)
    writeBin(as.integer(data$ints[idx][[1]]), fd)
  }
  writeBin(as.integer(length(data$doubles)), fd)
  for (idx in seq_along(data$doubles)) {
    writeBin(as.integer(nchar(names(data$doubles)[idx])), fd)
    writeBin(as.character(names(data$doubles)[idx]), fd)
    writeBin(as.integer(length(data$doubles[idx][[1]])), fd)
    writeBin(as.double(data$doubles[idx][[1]]), fd)
  }
  writeBin(as.integer(length(data$characters)), fd)
  for (idx in seq_along(data$characters)) {
    writeBin(as.integer(nchar(names(data$characters)[idx])), fd)
    writeBin(as.character(names(data$characters)[idx]), fd)
    writeBin(as.integer(nchar(data$characters[idx][[1]])), fd)
    writeBin(as.character(data$characters[idx][[1]]), fd)
  }
  writeBin(as.integer(length(data$matrices)), fd)
  for (idx in seq_along(data$matrices)) {
    writeBin(as.integer(nchar(names(data$matrices)[idx])), fd)
    writeBin(as.character(names(data$matrices)[idx]), fd)
    writeBin(as.integer(data$matrices[idx][[1]][1:2]), fd)
    writeBin(as.double(data$matrices[idx][[1]][-(1:2)]), fd)
  }
  writeBin(as.integer(length(data$smatrices)), fd)
  for (idx in seq_along(data$smatrices)) {
    writeBin(as.integer(nchar(names(data$smatrices)[idx])), fd)
    writeBin(as.character(names(data$smatrices)[idx]), fd)
    writeBin(as.integer(data$smatrices[idx][[1]][1:3]), fd)
    nn <- as.integer(data$smatrices[idx][[1]][3])
    writeBin(as.integer(data$smatrices[idx][[1]][3 + 1:nn]), fd)
    writeBin(as.integer(data$smatrices[idx][[1]][3 + nn + 1:nn]), fd)
    writeBin(as.double(data$smatrices[idx][[1]][3 + 2 * nn + 1:nn]), fd)
  }
  close(fd)
}

## ----- Proposed writer: same bytes, contiguous ranges, no re-coercion of doubles --
write_new <- function(data, file.data) {
  fd <- file(file.data, "wb")
  on.exit(close(fd))
  put_name <- function(nm) {
    writeBin(as.integer(nchar(nm)), fd)
    writeBin(as.character(nm), fd)
  }
  rng <- function(from, len) seq.int(from, length.out = len)
  writeBin(as.integer(length(data$ints)), fd)
  for (idx in seq_along(data$ints)) {
    put_name(names(data$ints)[idx])
    v <- data$ints[[idx]]
    writeBin(as.integer(length(v)), fd)
    writeBin(as.integer(v), fd)
  }
  writeBin(as.integer(length(data$doubles)), fd)
  for (idx in seq_along(data$doubles)) {
    put_name(names(data$doubles)[idx])
    v <- data$doubles[[idx]]
    writeBin(as.integer(length(v)), fd)
    writeBin(as.double(v), fd)
  }
  writeBin(as.integer(length(data$characters)), fd)
  for (idx in seq_along(data$characters)) {
    put_name(names(data$characters)[idx])
    v <- data$characters[[idx]]
    writeBin(as.integer(nchar(v)), fd)
    writeBin(as.character(v), fd)
  }
  writeBin(as.integer(length(data$matrices)), fd)
  for (idx in seq_along(data$matrices)) {
    put_name(names(data$matrices)[idx])
    v <- data$matrices[[idx]]
    writeBin(as.integer(v[1:2]), fd)
    writeBin(v[rng(3L, length(v) - 2L)], fd)
  }
  writeBin(as.integer(length(data$smatrices)), fd)
  for (idx in seq_along(data$smatrices)) {
    put_name(names(data$smatrices)[idx])
    v <- data$smatrices[[idx]]
    nn <- as.integer(v[3L])
    writeBin(as.integer(v[1:3]), fd)
    writeBin(as.integer(v[rng(4L, nn)]), fd)
    writeBin(as.integer(v[rng(4L + nn, nn)]), fd)
    writeBin(v[rng(4L + 2L * nn, nn)], fd)
  }
}

## ----- Proposed convert: one transpose for dense, dgC fast path for sparse --------
convert_new <- function(n = 0L, model = NULL, shlib = NULL, debug = 0L, ...) {
  a <- c(n = n, model = model, shlib = shlib, debug = debug, list(...))
  if (any(names(a) == "")) {
    stop("Unnamed arguments are not allowed")
  }
  res <- list(ints = list(), doubles = list(), characters = list(), matrices = list(), smatrices = list())
  for (idx in seq_along(a)) {
    xx <- a[[idx]]
    nm <- names(a)[idx]
    if (is.matrix(xx)) {
      ## row-major storage: t() gives exactly the old matrix(t(xx), ...) data
      res$matrices[[nm]] <- c(nrow(xx), ncol(xx), as.numeric(t(xx)))
    } else if (is(xx, "Matrix")) {
      if (!inherits(xx, "dgTMatrix")) {
        xx <- e$inla.as.sparse(xx)
      }
      res$smatrices[[nm]] <- c(nrow(xx), ncol(xx), length(xx@x), xx@i, xx@j, xx@x)
    } else if (is.integer(xx)) {
      res$ints[nm] <- a[idx]
    } else if (is.character(xx)) {
      res$characters[nm] <- a[idx]
    } else if (is.double(xx)) {
      res$doubles[nm] <- a[idx]
    } else {
      stop(paste0("Unknown type: ", nm, " ", idx))
    }
  }
  res
}

## ----- Checks and timings ---------------------------------------------------------
conv_args <- list(n = as.integer(m * m), model = "inla_cgeneric_x", shlib = "/tmp/x.so", debug = 0L,
  C = C, G = G, GG = GG, B = B, theta0 = c(1, 2), ntheta = 2L, name = "abc")
d0 <- do.call(e$inla.cgeneric.convert.arguments, conv_args)
d1 <- do.call(convert_new, conv_args)
cat("convert identical:", identical(d0, d1), "\n")
f0 <- tempfile()
f1 <- tempfile()
write_cur(d0, f0)
write_new(d0, f1)
cat("written files byte-identical:", identical(readBin(f0, "raw", file.size(f0)), readBin(f1, "raw", file.size(f1))),
  sprintf("(%.1f MB)\n", file.size(f0) / 2^20))

tm <- mb(
  convert_current = do.call(e$inla.cgeneric.convert.arguments, conv_args),
  convert_new = do.call(convert_new, conv_args),
  write_current = write_cur(d0, f0),
  write_new = write_new(d0, f1),
  times = 10
)
tm$min <- round(tm$min / 1000, 1)
tm$median <- round(tm$median / 1000, 1)
names(tm)[2:3] <- c("min_ms", "median_ms")
print(tm, row.names = FALSE)
cat(sprintf("convert speed-up %.2fx, write speed-up %.2fx\n", tm$median_ms[1] / tm$median_ms[2], tm$median_ms[3] / tm$median_ms[4]))
gc0 <- gc(reset = TRUE)
invisible(write_cur(d0, f0))
g1 <- gc()
invisible(gc(reset = TRUE))
invisible(write_new(d0, f1))
g2 <- gc()
cat(sprintf("peak Vcells MB during write: current %.0f, new %.0f\n", g1[2, 6], g2[2, 6]))
