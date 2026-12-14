suppressPackageStartupMessages({library(Matrix); library(MatrixModels)})
inla.is.matrix <- function(x) is.matrix(x) || is(x, "Matrix")
inla.na.action <- function(x, ...) { for (k in seq_along(x)) if ((is.numeric(x[[k]]) || inla.is.matrix(x[[k]])) && !is.factor(x[[k]])) x[[k]][is.na(x[[k]])] <- 0; na.pass(x) }
inla.na.action.new <- function(x, ...) { for (k in seq_along(x)) if ((is.numeric(x[[k]]) || inla.is.matrix(x[[k]])) && !is.factor(x[[k]]) && anyNA(x[[k]])) x[[k]][is.na(x[[k]])] <- 0; na.pass(x) }
mm_cur <- function(fml, d, contrasts = NULL) MatrixModels::model.Matrix(fml, data = model.frame(fml, d, na.action = inla.na.action), contrasts.arg = contrasts, sparse = TRUE)
mm_new <- function(fml, d, contrasts = NULL) {
  fix.mf <- model.frame(fml, d, na.action = inla.na.action)
  if (is.null(contrasts) && ncol(fix.mf) > 1L && all(attr(attr(fix.mf, "terms"), "order") <= 1L) &&
      all(vapply(fix.mf[-1L], function(v) is.numeric(v) && is.null(dim(v)), NA))) {
    dmm <- model.matrix(fml, data = fix.mf)
    new("dsparseModelMatrix", as(as(as(dmm, "CsparseMatrix"), "generalMatrix"), "dMatrix"),
        assign = attr(dmm, "assign"), contrasts = setNames(list(), character(0)))
  } else MatrixModels::model.Matrix(fml, data = fix.mf, contrasts.arg = contrasts, sparse = TRUE)
}
set.seed(4)
n <- 2000
d <- data.frame(y...fake = Inf, x1 = rnorm(n), x2 = rnorm(n), x3 = rnorm(n), xi = sample(0:3, n, TRUE), xz = 0,
                xna = replace(rnorm(n), c(3, 10), NA), xsp = rbinom(n, 1, 0.1) * rnorm(n), xneg0 = -0 * rnorm(n),
                xnan = replace(rnorm(n), 5, NaN), xbig = c(1e300, rnorm(n - 1)), g = factor(sample(letters[1:3], n, TRUE)))
fmls <- list(y...fake ~ x1 + x2 + x3 + 1, y...fake ~ x1 - 1, y...fake ~ xi + xz + 1, y...fake ~ xna + xsp + 1,
             y...fake ~ log1p(abs(x1)) + I(x2^2) + 1, y...fake ~ xneg0 + 1, y...fake ~ xnan + 1, y...fake ~ x1 + 0,
             y...fake ~ 1, y...fake ~ x1 + g + 1, y...fake ~ x1:x2 + 1, y...fake ~ xbig + 1, y...fake ~ x1 + x1 + 1,
             y...fake ~ scale(x1) + 1, y...fake ~ as.numeric(g) + 1)
for (f in fmls) {
  a <- tryCatch(mm_cur(f, d), error = function(e) paste("ERR", conditionMessage(e)))
  b <- tryCatch(mm_new(f, d), error = function(e) paste("ERR", conditionMessage(e)))
  cat(sprintf("%-40s identical=%s\n", deparse(f), identical(a, b)))
  if (!identical(a, b) && !is.character(a)) print(all.equal(a, b))
}
## d as list (not data.frame), like the inla code path line 738
dl <- as.list(d[c("y...fake", "x1", "x2")])
cat("list data:", identical(mm_cur(y...fake ~ x1 + x2 + 1, dl), mm_new(y...fake ~ x1 + x2 + 1, dl)), "\n")
## single-row
cat("n=1:", identical(mm_cur(y...fake ~ x1 + 1, d[1, ]), mm_new(y...fake ~ x1 + 1, d[1, ])), "\n")
## na.action
for (f in list(y...fake ~ x1 + x2 + x3, y...fake ~ xna + xsp + g)) cat("na.action identical frames:", identical(model.frame(f, d, na.action = inla.na.action), model.frame(f, d, na.action = inla.na.action.new)), "\n")
## timings
for (n in c(1e4, 1e5, 1e6)) {
  d <- data.frame(y...fake = Inf, x1 = rnorm(n), x2 = rnorm(n), x3 = rnorm(n), x4 = rnorm(n), x5 = rnorm(n))
  f <- y...fake ~ x1 + x2 + x3 + x4 + x5 + 1
  tc <- replicate(5, system.time(mm_cur(f, d))[["elapsed"]]); tn <- replicate(5, system.time(mm_new(f, d))[["elapsed"]])
  tic <- replicate(5, system.time(mm_cur(y...fake ~ 1, d))[["elapsed"]])
  fc <- replicate(5, system.time(model.frame(f, d, na.action = inla.na.action))[["elapsed"]]); fn <- replicate(5, system.time(model.frame(f, d, na.action = inla.na.action.new))[["elapsed"]])
  cat(sprintf("n=%g  model.Matrix cur med=%.4f min=%.4f | new med=%.4f min=%.4f | intercept-only cur=%.4f | model.frame cur med=%.4f min=%.4f new med=%.4f min=%.4f\n",
              n, median(tc), min(tc), median(tn), min(tn), median(tic), median(fc), min(fc), median(fn), min(fn)))
}
