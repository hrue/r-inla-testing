suppressMessages({library(INLA); library(Matrix)})
set.seed(1)
for (nlc in c(2000, 8000)) {
  W <- rsparsematrix(nlc, 300, density = 0.05)
  td <- system.time(lc1 <- inla.make.lincombs(t = as.matrix(W)))[["elapsed"]]
  ts <- system.time(lc2 <- inla.make.lincombs(t = W))[["elapsed"]]
  cat(sprintf("inla.make.lincombs nlc=%d: dense input %.2f s, sparse input %.2f s (sparse path scans all nnz per row)\n", nlc, td, ts))
}
