suppressPackageStartupMessages(library(Matrix))
set.seed(1)
n <- 1e5
d <- data.frame(y...fake = rnorm(n), x1 = rnorm(n), x2 = c(0, rnorm(n-1)), x3 = rpois(n, 0.3), x4 = rnorm(n), x5 = rnorm(n))
d$x2[sample(n, 100)] <- 0
na.act <- function(x, ...) { for (k in seq_along(x)) if (is.numeric(x[[k]]) && !is.factor(x[[k]])) x[[k]][is.na(x[[k]])] <- 0; na.pass(x) }
for (f in list(y...fake ~ x1 + x2 + x3 + x4 + x5, y...fake ~ x1 * x2 + I(x3^2) + poly(x4, 2) - 1, y...fake ~ 1)) {
  mf <- model.frame(f, d, na.action = na.act)
  a <- MatrixModels::model.Matrix(f, data = mf, sparse = TRUE)
  dm <- model.matrix(f, data = mf)
  b <- as(as(as(dm, "CsparseMatrix"), "generalMatrix"), "dMatrix")
  b2 <- new("dsparseModelMatrix", b, assign = attr(dm, "assign"), contrasts = if (is.null(attr(dm, "contrasts"))) list() else attr(dm, "contrasts"))
  cat("identical:", identical(a, b2), " all.equal:", isTRUE(all.equal(a, b2)), " nnz:", length(a@x), length(b2@x), "\n")
  if (!identical(a, b2)) { print(str(attributes(a)[c("Dimnames")])); print(str(attributes(b2)[c("Dimnames")])) }
  print(rbind(sparse = system.time(for(k in 1:3) MatrixModels::model.Matrix(f, data = mf, sparse = TRUE))[3]/3,
              dense_conv = system.time(for (k in 1:3) {dm <- model.matrix(f, data = mf); b <- new("dsparseModelMatrix", as(as(as(dm, "CsparseMatrix"), "generalMatrix"), "dMatrix"), assign = attr(dm, "assign"), contrasts = list())})[3]/3))
}
f <- y...fake ~ x1 + x2 + x3 + x4 + x5
mf <- model.frame(f, d, na.action = na.act)
a <- MatrixModels::model.Matrix(f, data = mf, sparse = TRUE)
dm <- model.matrix(f, data = mf)
b2 <- new("dsparseModelMatrix", as(as(as(dm, "CsparseMatrix"), "generalMatrix"), "dMatrix"), assign = attr(dm, "assign"), contrasts = list())
for (s in slotNames(a)) cat(s, identical(slot(a, s), slot(b2, s)), "\n")
print(str(a@factors)); print(str(b2@factors)); print(a@contrasts); print(str(attributes(a)))
