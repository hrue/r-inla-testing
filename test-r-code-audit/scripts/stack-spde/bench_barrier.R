source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/stack-spde/setup.R")
## Proposed vectorised replacement for the non-INLAspacetime branch of inla.barrier.fem()
barrier_fem_vec <- function(mesh, Omega) {
  tv <- mesh$graph$tv
  n <- mesh$n
  x <- mesh$loc[, 1]; y <- mesh$loc[, 2]
  i1 <- tv[, 1]; i2 <- tv[, 2]; i3 <- tv[, 3]
  ## Ts = cbind(p2 - p1, p3 - p1), per triangle
  a11 <- x[i2] - x[i1]; a21 <- y[i2] - y[i1]
  a12 <- x[i3] - x[i1]; a22 <- y[i3] - y[i1]
  detT <- a11 * a22 - a12 * a21
  twice_area <- abs(detT)
  area <- twice_area * 0.5
  ## Identity (mass) matrix: diagonal 1/12, off-diagonal 1/24 of twice the area,
  ## in the same triplet order as the loop version (per triangle: 3 diag, 6 off)
  nt <- nrow(tv)
  ii <- rbind(i1, i2, i3, i1, i2, i1, i3, i2, i3)
  jj <- rbind(i1, i2, i3, i2, i1, i3, i1, i3, i2)
  xx <- rbind(twice_area / 12, twice_area / 12, twice_area / 12,
              twice_area / 24, twice_area / 24, twice_area / 24,
              twice_area / 24, twice_area / 24, twice_area / 24)
  I <- sparseMatrix(i = as.vector(ii), j = as.vector(jj), x = as.vector(xx),
                    dims = c(n, n), repr = "T")
  ## Laplacian: area * Nphi_k' (Ts'Ts)^{-1} Nphi_m with Nphi = rbind(c(-1,-1), c(1,0), c(0,1))
  g11 <- a11 * a11 + a21 * a21; g12 <- a11 * a12 + a21 * a22; g22 <- a12 * a12 + a22 * a22
  dg <- g11 * g22 - g12 * g12
  h11 <- g22 / dg; h12 <- -g12 / dg; h22 <- g11 / dg
  N <- rbind(c(-1, -1), c(1, 0), c(0, 1))
  lap_entry <- function(k, m) {
    area * (N[k, 1] * (h11 * N[m, 1] + h12 * N[m, 2]) + N[k, 2] * (h12 * N[m, 1] + h22 * N[m, 2]))
  }
  pv <- list(i1, i2, i3)
  D <- lapply(Omega, function(sub) {
    len <- length(sub)
    ## loop version stores (k, m) block at offset (3 * m + k - 4) * len, i.e. k fastest
    ii <- jj <- xx <- vector("list", 9)
    for (m in 1:3) for (k in 1:3) {
      b <- 3 * m + k - 3
      ii[[b]] <- pv[[k]][sub]; jj[[b]] <- pv[[m]][sub]; xx[[b]] <- lap_entry(k, m)[sub]
    }
    sparseMatrix(i = unlist(ii), j = unlist(jj), x = unlist(xx), dims = c(n, n), repr = "T")
  })
  C <- lapply(Omega, function(sub) {
    w <- rep(area[sub], 3)
    Ck <- numeric(n)
    s <- rowsum(w, c(i1[sub], i2[sub], i3[sub]))
    Ck[as.integer(rownames(s))] <- s[, 1]
    Ck / 3
  })
  list(I = I, D = D, C = C, hdim = length(Omega))
}
for (target in c(2000, 5000)) {
  mesh <- make_mesh(target)
  set.seed(3)
  nt <- nrow(mesh$graph$tv)
  barrier <- which(rowMeans(matrix(mesh$loc[mesh$graph$tv, 1], nt, 3)) > 0.6 &
                   rowMeans(matrix(mesh$loc[mesh$graph$tv, 2], nt, 3)) < 0.5)
  Omega <- list(setdiff(seq_len(nt), barrier), barrier)
  old <- suppressWarnings(e$inla.barrier.fem(mesh, barrier.triangles = barrier))
  new <- barrier_fem_vec(mesh, Omega)
  ok <- isTRUE(all.equal(as(old$I, "CsparseMatrix"), as(new$I, "CsparseMatrix"))) &&
        all(mapply(function(a, b) isTRUE(all.equal(as(a, "CsparseMatrix"), as(b, "CsparseMatrix"))), old$D, new$D)) &&
        isTRUE(all.equal(old$C, new$C))
  cmp(sprintf("barrier.fem nodes=%d tri=%d", mesh$n, nt),
      function() suppressWarnings(e$inla.barrier.fem(mesh, barrier.triangles = barrier)),
      function() barrier_fem_vec(mesh, Omega), paste("all.equal", ok), reps = 1)
  ## downstream precision from old vs new FEM: same sparsity pattern, equal values
  qo <- e$inla.barrier.q(old, ranges = c(1, 0.2), sigma = 1); qn <- e$inla.barrier.q(new, ranges = c(1, 0.2), sigma = 1)
  cat("  Q pattern identical:", identical(qo@i, qn@i) && identical(qo@j, qn@j), " Q values all.equal:", isTRUE(all.equal(qo@x, qn@x)), "\n")
  ## rgeneric Q() evaluation cost
  fem <- old
  cmp(sprintf("barrier.q (per theta) nodes=%d", mesh$n),
      function() e$inla.barrier.q(fem, ranges = c(1, 0.2), sigma = 1),
      function() e$inla.barrier.q(fem, ranges = c(1, 0.2), sigma = 1), "same fn", reps = 5)
}
