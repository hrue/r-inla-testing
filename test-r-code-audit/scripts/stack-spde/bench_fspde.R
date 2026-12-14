source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/stack-spde/setup.R")
for (target in c(5000, 50000)) {
  mesh <- make_mesh(target)
  sp <- inla.spde2.pcmatern(mesh, prior.range = c(0.1, 0.5), prior.sigma = c(1, 0.5))
  sp_ns <- inla.spde2.matern(mesh, B.tau = cbind(0, 1, 0, mesh$loc[, 1]), B.kappa = cbind(0, 0, 1, 0))
  cat("mesh", mesh$n, ": BLC rows stationary", nrow(sp$param.inla$BLC), " non-stationary", nrow(sp_ns$param.inla$BLC), "\n")
  Rprof("prof_f.out", interval = 0.002)
  t1 <- system.time(for (i in 1:3) ff <- INLA::f(field, model = sp))[3] / 3
  Rprof(NULL)
  t2 <- system.time(ff2 <- INLA::f(field, model = sp_ns))[3]
  cat(sprintf("  f(field, model = spde): %.3f s (stationary)  %.3f s (non-stationary)\n", t1, t2))
  print(head(summaryRprof("prof_f.out")$by.total, 14))
}
