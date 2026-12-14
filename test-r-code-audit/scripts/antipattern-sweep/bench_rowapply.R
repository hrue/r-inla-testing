## Benchmark: row-wise apply(..., 1, function(x) all(is.na(x))) in
## inla.create.data.file() versus rowSums(!is.na(.)) == 0
set.seed(1)
res <- data.frame()
for (n in c(1e4, 1e5, 5e5)) {
  for (p in c(1, 3, 5)) {
    df <- as.data.frame(matrix(rnorm(n * p), n, p)); names(df) <- paste0("Y", 1:p)
    df[sample(n * p, n * p / 10) %% n + 1, sample(p, 1)] <- NA
    df[sample(n, n / 20), ] <- NA
    resp <- cbind(IDX = seq_len(n) - 1L, df)  # as in create.data.file: a data.frame
    col.y <- grep("^Y[0-9]+", names(resp))
    t1 <- system.time(a <- apply(resp[, col.y, drop = FALSE], 1, function(x) all(is.na(x))))[["elapsed"]]
    t2 <- system.time(b <- rowSums(!is.na(resp[, col.y, drop = FALSE])) == 0)[["elapsed"]]
    t3 <- system.time(a2 <- apply(resp[, col.y, drop = FALSE], 1, function(x) anyNA(x)))[["elapsed"]]
    t4 <- system.time(b2 <- rowSums(is.na(resp[, col.y, drop = FALSE])) > 0)[["elapsed"]]
    stopifnot(identical(unname(a), unname(b)), identical(unname(a2), unname(b2)), identical(names(a), names(b)))
    res <- rbind(res, data.frame(n = n, ncol_y = p, all_na_apply = t1, all_na_rowSums = t2, x_all = round(t1 / max(t2, 1e-3)),
                                 any_na_apply = t3, any_na_rowSums = t4, x_any = round(t3 / max(t4, 1e-3))))
  }
}
print(res)
