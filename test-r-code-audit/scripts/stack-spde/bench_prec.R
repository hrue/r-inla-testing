source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/stack-spde/setup.R")
for (target in c(5000, 50000)) {
  mesh <- make_mesh(target)
  sp <- e$inla.spde2.pcmatern(mesh, prior.range = c(0.1, 0.5), prior.sigma = c(1, 0.5))
  spc <- sp
  for (m in c("M0", "M1", "M2")) spc$param.inla[[m]] <- as(sp$param.inla[[m]], "CsparseMatrix")
  ## alternative formula: Q = D0 (D1 M0 D1 + D12 M1 + M1' D12 + M2) D0 via row/col scaling of CSC
  prec_new <- function(spde, theta) {
    phi0 <- as.vector(e$inla.spde2.theta2phi0(spde, theta))
    phi1 <- as.vector(e$inla.spde2.theta2phi1(spde, theta))
    phi2 <- as.vector(e$inla.spde2.theta2phi2(spde, theta))
    M0 <- spde$param.inla$M0; M1 <- spde$param.inla$M1; M2 <- spde$param.inla$M2
    D12 <- Diagonal(spde$n.spde, phi1 * phi2)
    D1 <- Diagonal(spde$n.spde, phi1); D0 <- Diagonal(spde$n.spde, phi0)
    D0 %*% (D1 %*% M0 %*% D1 + D12 %*% M1 + t(M1) %*% D12 + M2) %*% D0
  }
  qo <- e$inla.spde2.precision(sp, theta = c(0.1, -0.2)); qn <- prec_new(spc, c(0.1, -0.2))
  cmp(sprintf("spde2.precision nodes=%d (dgT vs dgC M's)", mesh$n),
      function() e$inla.spde2.precision(sp, theta = c(0.1, -0.2)),
      function() prec_new(spc, c(0.1, -0.2)), identical(qo, qn), reps = 10)
}
