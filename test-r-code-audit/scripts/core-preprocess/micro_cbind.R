suppressPackageStartupMessages(library(Matrix))
library(microbenchmark)
set.seed(1)
n <- 2e4
indN <- seq(0L, n - 1L)
x <- rnorm(n)
mm <- MatrixModels::model.Matrix(~ g, data = data.frame(g = factor(sample(1:2000, n, TRUE))), sparse = TRUE)
print(class(mm))
print(summary(microbenchmark(
  cbind_int_dbl = cbind(indN, x),
  cbind_dbl_dbl = cbind(as.double(indN), x),
  matrix_c = matrix(c(indN, x), ncol = 2L),
  extract_S4 = as.numeric(mm[, 5]),
  times = 200), unit = "us"))[, c("expr", "min", "median", "mean")]
