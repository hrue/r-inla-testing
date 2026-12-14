suppressMessages(library(microbenchmark))
n <- 9e5
set.seed(1)
M <- cbind(ind = seq(0L, n - 1L), scale = rep(1, n), y = rnorm(n))
f <- tempfile()
print(microbenchmark(
  as.vector = { x <- as.vector(M); NULL },
  as.double.as.vector = { x <- as.double(as.vector(M)); NULL },
  writeBin_asvector = { con <- file(f, "wb"); writeBin(as.double(as.vector(M)), con); close(con) },
  writeBin_percol = { con <- file(f, "wb"); for (k in seq_len(ncol(M))) writeBin(M[, k], con); close(con) },
  times = 30), unit = "ms")
