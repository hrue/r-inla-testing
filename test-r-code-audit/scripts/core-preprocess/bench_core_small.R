## Micro-benchmarks for P6 (duplicate covariate file), P6b (repeated match),
## P7 (na.action copies) and P8 (dense model matrix path), n = 1e6.
source("load_repo.R")
suppressPackageStartupMessages(library(microbenchmark))
e <- load_repo()
set.seed(1)
n <- 1e6
indN <- seq(0L, n - 1L)
xx <- as.numeric(sample(1:5000, n, TRUE))
loc <- sort(unique(xx))
cov <- match(xx, loc) - 1L
dd <- tempfile("p6"); dir.create(dd)

## P6: one redundant cbind + write of an n x 2 file per f() term
p6 <- summary(microbenchmark(
  extra_cov_write = {f <- e$inla.tempfile(tmpdir = dd); e$inla.write.fmesher.file(as.matrix(cbind(indN, cov)), filename = f)},
  times = 10), unit = "ms")

## P6b: match() computed twice vs once
twice <- function() { cv <- match(xx, loc) - 1L + 0L; i.cov <- is.na(match(xx, loc)); list(cv, i.cov) }
once <- function() { m <- match(xx, loc); cv <- m - 1L + 0L; i.cov <- is.na(m); list(cv, i.cov) }
stopifnot(identical(twice(), once()))
p6b <- summary(microbenchmark(match_twice = twice(), match_once = once(), times = 10), unit = "ms")

## P7: inla.na.action over a model frame without NAs
d <- data.frame(y = rnorm(n), x1 = rnorm(n), x2 = rnorm(n), x3 = rnorm(n), x4 = rnorm(n), x5 = rnorm(n))
na_cur <- function(x, ...) { for (k in seq_along(x)) if ((is.numeric(x[[k]]) || e$inla.is.matrix(x[[k]])) && !is.factor(x[[k]])) x[[k]][is.na(x[[k]])] <- 0; na.pass(x) }
na_new <- function(x, ...) { for (k in seq_along(x)) if ((is.numeric(x[[k]]) || e$inla.is.matrix(x[[k]])) && !is.factor(x[[k]]) && anyNA(x[[k]])) x[[k]][is.na(x[[k]])] <- 0; na.pass(x) }
f <- y ~ x1 + x2 + x3 + x4 + x5
stopifnot(identical(model.frame(f, d, na.action = na_cur), model.frame(f, d, na.action = na_new)))
d2 <- d; d2$x1[sample(n, 1000)] <- NA
stopifnot(identical(model.frame(f, d2, na.action = na_cur), model.frame(f, d2, na.action = na_new)))
p7 <- summary(microbenchmark(mf_na_cur = model.frame(f, d, na.action = na_cur), mf_na_new = model.frame(f, d, na.action = na_new), times = 10), unit = "ms")

## P8: MatrixModels::model.Matrix vs dense model.matrix + one conversion
mf <- model.frame(f, d, na.action = na_new)
mm_cur <- function() MatrixModels::model.Matrix(f, data = mf, sparse = TRUE)
mm_new <- function() { dm <- model.matrix(f, data = mf); new("dsparseModelMatrix", as(as(as(dm, "CsparseMatrix"), "generalMatrix"), "dMatrix"), assign = attr(dm, "assign"), contrasts = setNames(list(), character(0))) }
stopifnot(identical(mm_cur(), mm_new()))
p8 <- summary(microbenchmark(modelMatrix_cur = mm_cur(), modelMatrix_new = mm_new(), times = 5), unit = "ms")
print(rbind(p6, p6b, p7, p8)[, c("expr", "min", "median", "mean")])
unlink(dd, recursive = TRUE)
