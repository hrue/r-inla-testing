source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/verify-core-preprocess/loader.R")
e <- load_src()
library(microbenchmark)
dd <- tempfile(); dir.create(dd)
for (n in c(1e4, 1e5, 1e6)) {
  set.seed(1); indN <- seq(0L, n - 1L)
  xx <- sample(1:5000, n, TRUE); loc <- sort(unique(xx))
  cov <- match(xx, loc) - 1L + 0L
  m <- microbenchmark(
    write_one = e$inla.write.fmesher.file(as.matrix(cbind(indN, cov)), filename = file.path(dd, "f")),
    match_twice = {c1 <- match(xx, loc) - 1L; i1 <- is.na(match(xx, loc))},
    match_once = {m1 <- match(xx, loc); c2 <- m1 - 1L; i2 <- is.na(m1)},
    times = 15)
  s <- summary(m, unit = "ms")
  cat(sprintf("n=%g  write=%.2f ms  match2=%.2f  match1=%.2f  (storage %s)\n", n, s$median[1], s$median[2], s$median[3], typeof(cbind(indN, cov))))
}
