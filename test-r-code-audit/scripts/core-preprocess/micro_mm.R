suppressPackageStartupMessages(library(Matrix))
set.seed(1)
n <- 1e6
d <- data.frame(y...fake = rnorm(n), x1 = rnorm(n), x2 = rnorm(n), x3 = rnorm(n), x4 = rnorm(n), x5 = rnorm(n))
f <- y...fake ~ x1 + x2 + x3 + x4 + x5
mf <- model.frame(f, d, na.action = na.pass)
t1 <- system.time(for (k in 1:3) a <- MatrixModels::model.Matrix(f, data = mf, sparse = TRUE))/3
t2 <- system.time(for (k in 1:3) b <- model.matrix(f, data = mf))/3
t3 <- system.time(for (k in 1:3) b2 <- as(as(model.matrix(f, data = mf), "CsparseMatrix"), "generalMatrix"))/3
print(rbind(model.Matrix = t1, model.matrix = t2, dense_to_sparse = t3)[, 1:3])
