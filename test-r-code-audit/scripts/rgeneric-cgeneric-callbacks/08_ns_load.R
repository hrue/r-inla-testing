## Time namespace loads in a fresh vanilla R, cumulatively, in dependency order
pk <- c("methods", "Matrix", "rlang", "lifecycle", "withr", "MatrixModels", "sf", "dplyr", "tibble", "fmesher", "sTiles", "INLA")
tt <- numeric(0)
for (p in pk) {
  t0 <- proc.time()[[3]]
  suppressPackageStartupMessages(loadNamespace(p))
  tt[p] <- proc.time()[[3]] - t0
}
print(round(tt, 3))
cat("total:", round(sum(tt), 3), "s\n")
