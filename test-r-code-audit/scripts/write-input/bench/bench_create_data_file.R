## Benchmark: inla.create.data.file, data.frame cbind/subset (current) vs matrix
## cbind/subset (proposed) for the common single-response families.
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/write-input/common.R")
e <- load_repo(c("utils.R", "fmesher-io.R", "create.data.file.R"))

## the three steps of the gaussian branch, current
cur_steps <- function(ind, scale, y.orig) {
    response <- cbind(ind, scale, y.orig)
    null.dat <- is.na(response[, 3L])
    response <- response[!null.dat, ]
    if (anyNA(response)) stop("NA")
    as.matrix(response)
}
## proposed: same steps on a plain matrix
new_steps <- function(ind, scale, y.orig) {
    response <- cbind(ind, scale, as.matrix(y.orig))
    null.dat <- is.na(response[, 3L])
    response <- response[!null.dat, , drop = FALSE]
    if (anyNA(response)) stop("NA")
    response
}
for (n in c(1e5, 1e6)) {
  set.seed(1)
  y <- rnorm(n); y[sample(n, n / 10)] <- NA
  y.orig <- as.data.frame(y)
  ind <- seq(0L, n - 1L); scale <- rep(1.0, n)
  t0 <- median(replicate(5, system.time(a <<- cur_steps(ind, scale, y.orig))[["elapsed"]]))
  t1 <- median(replicate(5, system.time(b <<- new_steps(ind, scale, y.orig))[["elapsed"]]))
  ## only the values / storage matter for the file (dimnames are dropped by writeBin)
  stopifnot(identical(unname(a), unname(b)), identical(storage.mode(a), storage.mode(b)))
  cat(sprintf("gaussian n=%.0e: current %.3f s, matrix %.3f s, x%.1f (values identical)\n", n, t0, t1, t0 / t1))

  ## binomial: integer y and Ntrials -> integer matrix in both
  yb <- rbinom(n, 5, 0.3); yb[sample(n, n / 10)] <- NA
  yo <- as.data.frame(yb); Nt <- rep(5L, n)
  f0 <- function() { r <- cbind(ind, Nt, yo); r <- r[!is.na(r[, 3L]), ]; as.matrix(r) }
  f1 <- function() { r <- cbind(ind, Nt, as.matrix(yo)); r[!is.na(r[, 3L]), , drop = FALSE] }
  t0 <- median(replicate(5, system.time(a <<- f0())[["elapsed"]]))
  t1 <- median(replicate(5, system.time(b <<- f1())[["elapsed"]]))
  stopifnot(identical(unname(a), unname(b)), identical(storage.mode(a), storage.mode(b)))
  cat(sprintf("binomial n=%.0e: current %.3f s, matrix %.3f s, x%.1f (values+type identical: %s)\n", n, t0, t1, t0 / t1, storage.mode(a)))
}
## whole function at n = 1e6 for reference
n <- 1e6; set.seed(1); y <- rnorm(n); y[sample(n, n / 10)] <- NA
dd <- tempfile(tmpdir = wd_root); dir.create(dd)
cat("whole inla.create.data.file (gaussian, n=1e6):",
    median(replicate(3, system.time(e$inla.create.data.file(y.orig = y, family = "gaussian", data.dir = dd, file = file.path(dd, "x")))[["elapsed"]])), "s\n")
unlink(dd, recursive = TRUE)
