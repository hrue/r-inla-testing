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
set.seed(1); n <- 50
x <- rnorm(n)
d <- data.frame(y...fake = rep(Inf, n))
d$xc <- structure(x, class = "myclass")
d$xl <- structure(x, labels = c(a = 1), class = c("haven_labelled", "vctrs_vctr", "double"))
d$xa <- structure(x, foo = "bar")
d$xi <- 1:n
d$xlog <- x > 0
for (v in c("xc", "xl", "xa", "xi", "xlog")) {
  f <- as.formula(paste("y...fake ~", v, "+ 1"))
  a <- tryCatch(mm_cur(f, d), error = function(e) paste("ERR", conditionMessage(e)))
  b <- tryCatch(mm_new(f, d), error = function(e) paste("ERR", conditionMessage(e)))
  cat(v, "is.numeric:", is.numeric(d[[v]]), " identical:", identical(a, b), "\n")
  if (!identical(a, b)) { print(if (is.character(a)) a else colnames(a)); print(if (is.character(b)) b else colnames(b)) }
}
