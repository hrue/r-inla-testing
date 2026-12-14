inla.is.matrix <- function(x) is.matrix(x) || methods::is(x, "Matrix")
cur <- function(x, ...) { for (k in seq_along(x)) if ((is.numeric(x[[k]]) || inla.is.matrix(x[[k]])) && !is.factor(x[[k]])) x[[k]][is.na(x[[k]])] <- 0; na.pass(x) }
new <- function(x, ...) { for (k in seq_along(x)) if ((is.numeric(x[[k]]) || inla.is.matrix(x[[k]])) && !is.factor(x[[k]]) && anyNA(x[[k]])) x[[k]][is.na(x[[k]])] <- 0; na.pass(x) }
set.seed(1); n <- 1e6
d <- data.frame(y...fake = Inf, x1 = rnorm(n), x2 = rnorm(n), x3 = rnorm(n), x4 = rnorm(n), x5 = rnorm(n))
## extra live objects to make GC realistic (a session with a fitted model, lists etc.)
junk <- replicate(2e5, list(a = 1, b = "x"), simplify = FALSE)
f <- y...fake ~ x1 + x2 + x3 + x4 + x5
library(microbenchmark); b <- microbenchmark(cur = model.frame(f, d, na.action = cur), new = model.frame(f, d, na.action = new), times = 30)
print(summary(b, unit = "ms"))
