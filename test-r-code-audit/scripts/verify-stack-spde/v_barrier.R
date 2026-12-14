source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/verify-stack-spde/common.R")
e <- src_env(c("barrier.R", "sm.R"))
ex <- parse("/private/tmp/claude-501/s/600391098748/scratchpad/audit/stack-spde/bench_barrier.R")
eval(ex[[2]])  # barrier_fem_vec definition (auditor's proposal)
stopifnot(exists("barrier_fem_vec"))
set.seed(1)
bnd <- matrix(c(0, 0, 1, 0, 1, 1, 0, 1), 4, 2, byrow = TRUE)
res <- list()
for (me in c(0.035, 0.022)) {
  mesh <- fm_mesh_2d(loc.domain = bnd, max.edge = c(me, 4 * me), offset = c(0.02, 0.1))
  nt <- nrow(mesh$graph$tv)
  cx <- rowMeans(matrix(mesh$loc[mesh$graph$tv, 1], nt, 3)); cy <- rowMeans(matrix(mesh$loc[mesh$graph$tv, 2], nt, 3))
  barrier <- which(cx > 0.6 & cy < 0.5)
  Omega <- list(setdiff(seq_len(nt), barrier), barrier)
  to <- system.time(old <- suppressWarnings(suppressMessages(e$inla.barrier.fem(mesh, barrier.triangles = barrier))))[[3]]
  tn <- mtime(function() barrier_fem_vec(mesh, Omega), 5)
  new <- barrier_fem_vec(mesh, Omega)
  C <- function(M) as(M, "CsparseMatrix")
  aeI <- all.equal(C(old$I), C(new$I)); idI <- identical(C(old$I), C(new$I))
  aeD <- mapply(function(a, b) isTRUE(all.equal(C(a), C(b), tolerance = 1e-12)), old$D, new$D)
  aeC <- mapply(function(a, b) isTRUE(all.equal(a, b, tolerance = 1e-12)), old$C, new$C)
  maxrelD <- max(mapply(function(a, b) max(abs(C(a)@x - C(b)@x)) / max(abs(C(a)@x)), old$D, new$D))
  qo <- e$inla.barrier.q(old, ranges = c(1, 0.2), sigma = 1); qn <- e$inla.barrier.q(new, ranges = c(1, 0.2), sigma = 1)
  cat(sprintf("nodes %d tri %d | old %.0f ms new %.1f ms (%.0fx) | I all.equal %s identical %s | D all.equal(1e-12) %s maxrel %.1e | C %s | Q pattern same %s, Q max rel diff %.1e\n",
    mesh$n, nt, 1e3 * to, 1e3 * tn, to / tn, isTRUE(aeI), idI, all(aeD), maxrelD, all(aeC),
    identical(qo@i, qn@i) && identical(qo@j, qn@j), max(abs(qo@x - qn@x)) / max(abs(qo@x))))
  ## The Qx.idx caching uses which(Q@i <= Q@j) on the Q from the first call, and is reused later
  cat("   Qx.idx same:", identical(which(qo@i <= qo@j), which(qn@i <= qn@j)), "\n")
}
