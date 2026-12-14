## Verify finding 10: inla.lattice2node vectorisation
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/verify-graph-q-utils/common.R")
old <- load_repo("lattice2node.R")
new <- load_repo("lattice2node.R", extra = file.path(aud, "new_misc.R"))
set.seed(1)
for (m in c(200, 1000)) {
  N <- m * m
  ir <- sample(m, N, TRUE); ic <- sample(m, N, TRUE)
  t0 <- el(r0 <- old$inla.lattice2node(ir, ic, m, m)); t1 <- el(r1 <- new$inla.lattice2node(ir, ic, m, m))
  cat(sprintf("pairs=%7d old %.3f s new %.4f s identical %s\n", N, t0, t1, identical(r0, r1)))
}
t0 <- el(r0 <- old$inla.lattice2node.mapping(1000, 1000)); t1 <- el(r1 <- new$inla.lattice2node.mapping(1000, 1000))
cat(sprintf("mapping 1000x1000 old %.3f new %.3f identical %s\n", t0, t1, identical(r0, r1)))
## edge cases
M <- matrix(0, 3, 4)
cases <- list(
  matrix_input = list(row(M), col(M), 3, 4),
  named = list(c(a = 1, b = 2), c(1, 3), 3, 4),
  integer = list(1:3, c(2L, 2L, 2L), 3, 4),
  with_NA = list(c(1, NA), c(2, 3), 3, 4),
  scalar = list(2, 3, 3, 4),
  recycle = list(1:3, 2, 3, 4),
  empty = list(integer(0), integer(0), 3, 4))
for (nm in names(cases)) {
  a <- cases[[nm]]
  r0 <- do.call(old$inla.lattice2node, a); r1 <- do.call(new$inla.lattice2node, a)
  cat(sprintf("%-14s identical %s", nm, identical(r0, r1)))
  if (!identical(r0, r1)) cat("  old:", deparse(r0), " new:", deparse(r1))
  cat("\n")
}
