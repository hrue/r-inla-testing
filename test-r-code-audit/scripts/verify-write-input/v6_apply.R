## Verify finding 6: apply() row NA checks vs rowSums
set.seed(1)
for (n in c(1e4, 1e5, 1e6)) {
  df <- data.frame(IDX = seq_len(n), Y1 = rnorm(n), Y2 = rnorm(n), Y3 = rnorm(n), Y4 = rnorm(n), Y5 = rnorm(n))
  for (j in 2:6) df[[j]][runif(n) < 0.2] <- NA
  df[sample(n, n / 10), 2:6] <- NA
  df$Y3 <- factor(ifelse(is.na(df$Y3), NA, "a"))  # non-numeric column, to check rowSums(is.na()) still works
  col.y <- 2:6
  t0 <- system.time(a <- apply(df[, col.y, drop = FALSE], 1, function(x) all(is.na(x))))[["elapsed"]]
  t1 <- system.time(b <- rowSums(!is.na(df[, col.y, drop = FALSE])) == 0L)[["elapsed"]]
  t2 <- system.time(a1 <- apply(df[, 2, drop = FALSE], 1, function(x) anyNA(x)))[["elapsed"]]
  t3 <- system.time(b1 <- is.na(df[[2]]))[["elapsed"]]
  cat(sprintf("n=%g all-NA: apply %.3f rowSums %.4f identical(unname)=%s | 1-col anyNA: apply %.3f is.na %.5f identical=%s\n",
              n, t0, t1, identical(unname(a), unname(b)), t2, t3, identical(unname(a1), b1)))
}
## zero-row and zero-col edge cases
df0 <- data.frame(IDX = integer(0), Y1 = numeric(0))
print(identical(unname(apply(df0[, 2, drop = FALSE], 1, function(x) all(is.na(x)))), unname(rowSums(!is.na(df0[, 2, drop = FALSE])) == 0L)))
