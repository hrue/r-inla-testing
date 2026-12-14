## Benchmark: inla.num() --- formatC(format = "g", flag = "0") versus sprintf("%0*d")
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/antipattern-sweep/load_repo.R")
e <- compile_env(load_repo())
inla.num.new <- function(x, width = if (length(x) > 1L) inla.numlen(x) else 10L, digits = max(4L, width)) {
    ## Fast path for whole numbers that "%g" prints without an exponent
    ## (|x| < 10^digits); fall back to formatC() otherwise.
    if (is.numeric(x) && length(x) > 0L && !anyNA(x) && all(x == trunc(x)) &&
        all(abs(x) < min(10^digits, .Machine$integer.max))) {
        return(sprintf("%0*d", as.integer(width), as.integer(x)))
    }
    formatC(x, format = "g", width = width, flag = "0", digits = digits)
}
environment(inla.num.new) <- e
inla.num.new <- compiler::cmpfun(inla.num.new)
## Parity on edge cases
tests <- list(1:9, 1:10, 0:99, 1:1e5, 5, 0, 123456789, c(1, 10, 100), 99999L, 1e6, -3:3,
              2.5, c(1.5, 2), 1e12, numeric(0), 7L)
for (tt in tests) {
  a <- tryCatch(e$inla.num(tt), error = function(err) "ERR"); b <- tryCatch(inla.num.new(tt), error = function(err) "ERR")
  if (!identical(a, b)) { cat("MISMATCH for", head(tt), "\n"); print(head(a)); print(head(b)) }
}
for (w in c(3, 8, 12)) stopifnot(identical(e$inla.num(1:500, width = w), inla.num.new(1:500, width = w)))
library(microbenchmark)
res <- data.frame()
for (n in c(1e4, 2e5, 1e6)) {
  x <- seq_len(n)
  stopifnot(identical(e$inla.num(x), inla.num.new(x)))
  t1 <- median(replicate(5, system.time(e$inla.num(x))[["elapsed"]]))
  t2 <- median(replicate(5, system.time(inla.num.new(x))[["elapsed"]]))
  t3 <- median(replicate(5, system.time(paste0("Predictor.", e$inla.num(x)))[["elapsed"]]))
  res <- rbind(res, data.frame(n = n, formatC = t1, sprintf = t2, speedup = round(t1 / t2, 1)))
}
print(res)
