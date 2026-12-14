source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/stack-spde/setup.R")
mesh <- make_mesh(5000)
nt <- nrow(mesh$graph$tv)
barrier <- which(rowMeans(matrix(mesh$loc[mesh$graph$tv, 1], nt, 3)) > 0.6 &
                 rowMeans(matrix(mesh$loc[mesh$graph$tv, 2], nt, 3)) < 0.5)
fem <- suppressWarnings(e$inla.barrier.fem(mesh, barrier.triangles = barrier))
## Proposed: convert fem matrices to CSC once (in inla.barrier.fem), then
## Q = crossprod(A, Cinv %*% A) on CsparseMatrix; keep the same output pattern
fem_c <- fem
fem_c$I <- as(fem$I, "CsparseMatrix"); fem_c$D <- lapply(fem$D, as, "CsparseMatrix")
barrier_q_new <- function(fem, ranges, sigma = 1) {
  xi <- length(ranges)
  Cdiag <- ranges[1]^2 * fem$C[[1]]
  if (xi > 1) for (k in 2:xi) Cdiag <- Cdiag + ranges[k]^2 * fem$C[[k]]
  A <- fem$I
  for (k in 1:xi) A <- A + (ranges[k]^2 / 8.0) * fem$D[[k]]
  Q <- crossprod(A, Diagonal(x = 1.0 / Cdiag) %*% A) * (1 / sigma^2) / pi * 2
  inla.as.sparse(Q)
}
q_old <- e$inla.barrier.q(fem, ranges = c(1, 0.2), sigma = 1)
q_new <- barrier_q_new(fem_c, ranges = c(1, 0.2), sigma = 1)
cat("same pattern:", identical(q_old@i, q_new@i) && identical(q_old@j, q_new@j), " all.equal x:", isTRUE(all.equal(q_old@x, q_new@x)), "\n")
cmp("barrier.q per theta (5k nodes)",
    function() e$inla.barrier.q(fem, ranges = c(1, 0.2), sigma = 1),
    function() barrier_q_new(fem_c, ranges = c(1, 0.2), sigma = 1), "pattern", reps = 20)
