## ----- Shared helpers ---------------------------------------------------------
suppressPackageStartupMessages({
  library(INLA)
  library(microbenchmark)
})
repo <- "/Users/haziqj/GitHub/r-inla/.claude/worktrees/r-inla-speed-audit-42a1c5/rinla/R"

## Median and min in microseconds, one row per expression. The expressions
## are timed in the caller's frame.
mb <- function(..., times = 200L) {
  exprs <- as.list(substitute(list(...)))[-1]
  cl <- as.call(c(quote(microbenchmark::microbenchmark), exprs, list(times = times)))
  m <- suppressWarnings(eval(cl, parent.frame()))
  s <- summary(m, unit = "us")
  out <- s[, c("expr", "min", "median")]
  out$min <- round(out$min, 1)
  out$median <- round(out$median, 1)
  out
}
