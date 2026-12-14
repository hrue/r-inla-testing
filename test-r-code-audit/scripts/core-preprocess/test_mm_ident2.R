## Check P8: dense model.matrix -> dsparseModelMatrix is identical() to
## MatrixModels::model.Matrix for all-numeric vector-only model frames.
suppressPackageStartupMessages(library(Matrix))
set.seed(1)
n <- 2e4
d <- data.frame(y...fake = rnorm(n), x1 = rnorm(n), x2 = c(0, rnorm(n - 1)), x3 = rpois(n, 0.3),
                x4 = rnorm(n), x5 = sample(1:3, n, TRUE), z = 0)
d$x1[sample(n, 50)] <- NA
d$x2[sample(n, 100)] <- 0
na.act <- function(x, ...) { for (k in seq_along(x)) if ((is.numeric(x[[k]]) || is.matrix(x[[k]])) && !is.factor(x[[k]]) && anyNA(x[[k]])) x[[k]][is.na(x[[k]])] <- 0; na.pass(x) }
fs <- list(y...fake ~ x1 + x2 + x3 + x4 + x5 + 1, y...fake ~ x1 * x2 + I(x3^2) + log1p(abs(x4)) - 1,
           y...fake ~ x1:x2:x3 + x5 + 1, y...fake ~ z + x1 + 1, y...fake ~ x1 + 0, y...fake ~ x5 + x5:x1 + 1,
           y...fake ~ I(x1^2) + log1p(abs(x4)) + x5 + 1, y...fake ~ -1 + x3 + x5)
for (f in fs) {
  mf <- model.frame(f, d, na.action = na.act)
  ok <- all(attr(attr(mf, "terms"), "order") <= 1L) && all(vapply(mf[-1L], function(v) is.numeric(v) && is.null(dim(v)), NA))
  a <- MatrixModels::model.Matrix(f, data = mf, sparse = TRUE)
  dm <- model.matrix(f, data = mf)
  b <- new("dsparseModelMatrix", as(as(as(dm, "CsparseMatrix"), "generalMatrix"), "dMatrix"),
           assign = attr(dm, "assign"), contrasts = setNames(list(), character(0)))
  cat(format(deparse(f), width = 50), " eligible:", ok, " identical:", identical(a, b), "\n")
}
f <- y...fake ~ x1:x2:x3 + x5 + 1
mf <- model.frame(f, d, na.action = na.act)
a <- MatrixModels::model.Matrix(f, data = mf, sparse = TRUE)
dm <- model.matrix(f, data = mf)
b <- new("dsparseModelMatrix", as(as(as(dm, "CsparseMatrix"), "generalMatrix"), "dMatrix"), assign = attr(dm, "assign"), contrasts = setNames(list(), character(0)))
for (s in slotNames(a)) cat(s, identical(slot(a, s), slot(b, s)), "\n")
print(colnames(a)); print(colnames(b)); print(a@assign); print(b@assign); print(all.equal(as.matrix(a)[, colnames(b)], as.matrix(b)))
