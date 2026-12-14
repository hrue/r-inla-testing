suppressMessages(library(INLA)); inla.setOption(num.threads = "2:1")
library(microbenchmark)
## ---- finding 9: row apply vs rowSums ----
set.seed(1)
for (n in c(1e5, 5e5)) {
  m <- cbind(IDX = 1:n, matrix(rnorm(n * 3), n, 3, dimnames = list(NULL, paste0("Y", 1:3))))
  m[sample(length(m[, -1]), 0.1 * n * 3) + n] <- NA
  df <- as.data.frame(m)
  for (resp in list(m, df)) {
    a1 <- apply(resp[, 2:4, drop = FALSE], 1, function(x) all(is.na(x))); b1 <- rowSums(!is.na(resp[, 2:4, drop = FALSE])) == 0L
    a2 <- apply(resp[, 2, drop = FALSE], 1, function(x) anyNA(x)); b2 <- rowSums(is.na(resp[, 2, drop = FALSE])) > 0L
    cat(class(resp), "n=", n, "values identical:", identical(unname(a1), unname(b1)), identical(unname(a2), unname(b2)),
        " names identical:", identical(names(a1), names(b1)), identical(names(a2), names(b2)), "\n")
    print(summary(microbenchmark(apply = apply(resp[, 2:4, drop = FALSE], 1, function(x) all(is.na(x))),
      rowSums = rowSums(!is.na(resp[, 2:4, drop = FALSE])) == 0L, times = 5), unit = "ms")[, c("expr", "median")])
  }
}
## what class is response in create.data.file? check by tracing a gammacountmean or nmix? Just inspect source
## ---- finding 10: count cat calls & cost of sessionInfo in problem section ----
set.seed(1); n <- 1000
d <- data.frame(y = rnorm(n), x = rnorm(n), id = sample(1:50, n, TRUE), t = sample(1:100, n, TRUE)); d$t[1:100] <- 1:100
fml <- y ~ x + f(id, model = "iid") + f(t, model = "rw2")
r <- inla(fml, data = d)
cnt <- new.env(); cnt$n <- 0; cnt$app <- 0
trace(base::cat, quote({cnt$n <- cnt$n + 1; if (isTRUE(append) && is.character(file)) cnt$app <- cnt$app + 1}), print = FALSE)
r <- inla(fml, data = d)
untrace(base::cat)
cat("cat calls in a small fit:", cnt$n, " with file path + append:", cnt$app, "\n")
tf <- tempfile(); file.create(tf)
print(summary(microbenchmark(
  cat_append_300 = for (i in 1:300) cat("key = ", i, "\n", sep = " ", file = tf, append = TRUE),
  buffer_300 = { b <- character(300); for (i in 1:300) b[i] <- paste("key = ", i, "\n"); cat(b, sep = "", file = tf, append = TRUE) },
  sessionInfo = capture.output(sessionInfo()),
  times = 10), unit = "ms")[, c("expr", "median")])
