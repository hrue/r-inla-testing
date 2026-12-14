################################################################################
#
# Finding lincomb-names-sapply: sapply(gsub) vs vectorised gsub
#
################################################################################

## ----- Configuration ----------------------------------------------------------
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/verify-collect-results/common.R")
rd2 <- "/private/tmp/claude-501/s/600391098748/scratchpad/audit/collect-results/run2/inla.model/results.files-0000000000"
old_fn <- compiler::cmpfun(function(row.names) {
  row.names <- sapply(row.names, function(x) gsub("^lincomb[.]", "", x))
  names(row.names) <- NULL
  row.names
})
new_fn <- compiler::cmpfun(function(row.names) gsub("^lincomb[.]", "", row.names))

## ----- Correctness ------------------------------------------------------------
x <- c("lincomb.a", "lincomb.lincomb.b", "xlincomb.c", "lincombXd", "", NA, "lincomb.été", "lc1")
cat("identical edge vector:", identical(old_fn(x), new_fn(x)), "\n")
cat("length-1:", identical(old_fn("lincomb.z"), new_fn("lincomb.z")), "\n")
cat("empty: old", deparse(old_fn(character(0))), " new", deparse(new_fn(character(0))), "\n")
y <- x; Encoding(y[7]) <- "UTF-8"
cat("encodings:", identical(Encoding(old_fn(y)), Encoding(new_fn(y))), "\n")

## ----- Timing -----------------------------------------------------------------
for (n in c(1e3, 1e4, 1e5)) {
  v <- paste0("lincomb.lc", formatC(seq_len(n), width = 7, flag = "0"))
  stopifnot(identical(old_fn(v), new_fn(v)))
  t1 <- med(old_fn(v), 5); t2 <- med(new_fn(v), 5)
  cat(sprintf("n=%6d old %.4f s new %.4f s ratio %.0fx saving %.3f s\n", n, t1, t2, t1 / t2, t1 - t2))
}
## Whole lincomb collector on the auditor's 20000-lincomb run
e <- load_repo()
t <- med(e$inla.collect.lincomb(rd2, derived = TRUE), 3)
nl <- length(readLines(file.path(rd2, "lincombs.derived.all/NAMES")))
cat(sprintf("inla.collect.lincomb with %d lincombs: %.3f s\n", nl, t))
