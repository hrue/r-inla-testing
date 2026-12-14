## Edge cases for the proposed inla.interpret.vector.list / inla.interpret.vector
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/collect-results/common.R")
e <- load_repo(); p <- load_new()
old_list <- function(xx) { rr <- e$inla.interpret.vector.list(xx); lapply(rr, function(z) { colnames(z) <- c("x", "y"); z }) }
cases <- list(
  one_point = c(0, 1, 2.5, 0.1),
  one_marg = c(0, 3, 1, 2, 3, 4, 5, 6),
  zero_np_mixed = c(0, 2, 1, 2, 3, 4, 1, 0, 2, 1, 7, 8),
  variable = c(0, 1, 9, 9, 1, 2, 1, 2, 3, 4, 2, 1, 5, 6),
  with_na = c(0, 2, NA, 1, 2, NA, 1, 2, 3, NA, 5, 6),
  real_pred = e$inla.read.binary.file(file.path(rd, "predictor/marginal-densities.dat"))[1:8800]
)
for (nm in names(cases)) {
  ok <- identical(old_list(cases[[nm]]), p$inla.interpret.vector.list(cases[[nm]], colnames = c("x", "y")))
  ok2 <- identical(e$inla.interpret.vector.list(cases[[nm]]), p$inla.interpret.vector.list(cases[[nm]]))
  cat(sprintf("%-14s identical with colnames: %s   without: %s\n", nm, ok, ok2))
}
q <- list(c(0, 3, .1, 1, .5, 2, .9, 3, 1, 3, .1, 4, .5, 5, .9, 6), c(0, 1, NA, 2), c(0, 1, NaN, 2, 1, 1, NaN, 3))
for (x in q) cat("interpret.vector identical:", identical(e$inla.interpret.vector(x), p$inla.interpret.vector(x)), "\n")
