suppressPackageStartupMessages(library(Matrix)); library(microbenchmark)
set.seed(1); n <- 1e6
d <- data.frame(y...fake = rnorm(n), x1 = rnorm(n), x2 = rnorm(n), x3 = rnorm(n), x4 = rnorm(n), x5 = rnorm(n))
mm <- MatrixModels::model.Matrix(y...fake ~ ., data = model.frame(y...fake ~ ., d), sparse = TRUE)
stopifnot(identical(anyNA(mm), anyNA(mm@x)), identical(any(is.infinite(mm)), any(is.infinite(mm@x))))
print(summary(microbenchmark(anyNA_cur = anyNA(mm), anyNA_slot = anyNA(mm@x),
  isinf_cur = any(is.infinite(mm)), isinf_slot = any(is.infinite(mm@x)), dim = dim(mm)[1L], times = 10), unit = "ms")[, c("expr", "min", "median")])
