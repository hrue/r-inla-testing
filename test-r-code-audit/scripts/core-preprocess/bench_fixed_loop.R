## Benchmark: fixed-effects column loop in inla.core (inla.R:1406-1433),
## current vs proposed slot-based extraction + double index vector.
source("load_repo.R")
e <- load_repo()
library(microbenchmark)
set.seed(1)

current <- function(mm, indN, data.dir, write = TRUE) {
  nc <- ncol(mm)
  files <- character(nc)
  for (i in 1:nc) {
    fixed.eff <- cbind(indN, as.numeric(mm[, i]))
    fixed.eff <- fixed.eff[!is.na(fixed.eff[, 2]), , drop = FALSE]
    file.fixed <- e$inla.tempfile(tmpdir = data.dir)
    if (write) e$inla.write.fmesher.file(as.matrix(fixed.eff), filename = file.fixed)
    files[i] <- file.fixed
  }
  files
}

proposed <- function(mm, indN, data.dir, write = TRUE) {
  nc <- ncol(mm)
  nr <- nrow(mm)
  files <- character(nc)
  indN.dbl <- as.double(indN)
  is.csparse <- is(mm, "CsparseMatrix")
  if (is.csparse) {
    mp <- mm@p
    mi <- mm@i
    mx <- mm@x
  }
  for (i in seq_len(nc)) {
    if (is.csparse) {
      col <- numeric(nr)
      rng <- seq.int(mp[i] + 1L, length.out = mp[i + 1L] - mp[i])
      col[mi[rng] + 1L] <- mx[rng]
    } else {
      col <- as.numeric(mm[, i])
    }
    ok <- !is.na(col)
    fixed.eff <- if (all(ok)) cbind(indN.dbl, col) else cbind(indN.dbl[ok], col[ok])
    file.fixed <- e$inla.tempfile(tmpdir = data.dir)
    if (write) e$inla.write.fmesher.file(fixed.eff, filename = file.fixed)
    files[i] <- file.fixed
  }
  files
}

check_same <- function(mm, indN) {
  d1 <- tempfile("cur"); d2 <- tempfile("new"); dir.create(d1); dir.create(d2)
  f1 <- current(mm, indN, d1); f2 <- proposed(mm, indN, d2)
  same <- all(vapply(seq_along(f1), function(k) identical(unname(readBin(f1[k], "raw", file.size(f1[k]))), unname(readBin(f2[k], "raw", file.size(f2[k])))), TRUE))
  unlink(c(d1, d2), recursive = TRUE)
  same
}

run <- function(label, mm, times = 3) {
  indN <- seq(0L, nrow(mm) - 1L)
  cat("\n==", label, ": n =", nrow(mm), " ncol =", ncol(mm), " class =", class(mm)[1], "\n")
  cat("byte-identical files:", check_same(mm, indN), "\n")
  dd <- tempfile("bench"); dir.create(dd)
  print(summary(microbenchmark(
    current_nowrite = current(mm, indN, dd, write = FALSE),
    proposed_nowrite = proposed(mm, indN, dd, write = FALSE),
    current_write = current(mm, indN, dd, write = TRUE),
    proposed_write = proposed(mm, indN, dd, write = TRUE),
    times = times), unit = "s"))[, c("expr", "min", "median", "mean")]
  unlink(dd, recursive = TRUE)
}

## Scenario C: 2000-level factor, n = 2e4
n <- 2e4
dC <- data.frame(y = rnorm(n), x = rnorm(n), g = factor(sample(sprintf("L%04d", 1:2000), n, TRUE)))
mmC <- MatrixModels::model.Matrix(y ~ x + g, data = model.frame(y ~ x + g, dC), sparse = TRUE)
run("factor2000", mmC, times = 3)

## Scenario A: n = 1e6, 5 numeric covariates
n <- 1e6
dA <- data.frame(y = rnorm(n), x1 = rnorm(n), x2 = rnorm(n), x3 = rnorm(n), x4 = rnorm(n), x5 = rnorm(n))
mmA <- MatrixModels::model.Matrix(y ~ ., data = model.frame(y ~ ., dA), sparse = TRUE)
run("n1e6_p6", mmA, times = 3)
