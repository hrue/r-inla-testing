source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/stack-spde/setup.R")
## Proposed: same as inla.group but per-level medians via split() (one O(n) pass)
inla.group.new <- function(x, n = 25, method = c("cut", "quantile"), idx.only = FALSE) {
  core <- function(x, n = 25, method = c("cut", "quantile"), idx.only) {
    if (n < 1) stop("Number of groups must be > 0")
    if (n == 1) return(rep(median(x), length(x)))
    method <- match.arg(method)
    if (method == "cut") {
      a <- cut(x, n)
    } else {
      aq <- unique(quantile(x, probs = c(0, ppoints(n - 1), 1)))
      a <- cut(x, breaks = as.numeric(aq), include.lowest = TRUE)
    }
    idx <- as.integer(a)
    if (idx.only) return(as.numeric(idx))
    ## split() on the factor keeps empty levels (-> NA, as before)
    values <- vapply(split(x, a), function(xx) if (length(xx) > 0) median(xx) else NA_real_, 0.0,
                     USE.NAMES = FALSE)
    as.numeric(values[idx])
  }
  if (missing(x)) return(NULL)
  if (anyNA(x)) {
    idx.ok <- !is.na(x)
    x[idx.ok] <- core(x[idx.ok], n, method, idx.only)
    return(x)
  }
  core(x, n, method, idx.only)
}
set.seed(1)
for (N in c(1e5, 1e6)) for (ng in c(25, 100)) {
  x <- rnorm(N); x[sample.int(N, N / 100)] <- NA
  for (m in c("cut", "quantile")) {
    ok <- identical(e$inla.group(x, ng, m), inla.group.new(x, ng, m))
    cmp(sprintf("inla.group N=%g n=%d %s", N, ng, m),
        function() e$inla.group(x, ng, m), function() inla.group.new(x, ng, m), ok)
  }
}
## integer x with empty bins (median of integer -> numeric, NA for empty bins)
xi <- c(rep(1L, 100), rep(100L, 100))
cat("integer/empty bins identical:", identical(e$inla.group(xi, 10), inla.group.new(xi, 10)), "\n")
Rprof("prof_group.out", interval = 0.002); x <- rnorm(1e6); for (i in 1:3) e$inla.group(x, 100); Rprof(NULL)
print(head(summaryRprof("prof_group.out")$by.total, 12))
