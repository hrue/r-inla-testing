## End-to-end context for finding 2: share of inla() time spent in graph conversion/writing
suppressMessages({library(INLA); library(Matrix)}); inla.setOption(num.threads = "2:1")
grid_adj <- function(k) { nr <- k * k; idx <- matrix(1:nr, k, k)
  ii <- c(idx[-k, ], idx[, -k]); jj <- c(idx[-1, ], idx[, -1])
  sparseMatrix(i = c(ii, jj), j = c(jj, ii), x = 1, dims = c(nr, nr)) }
ns <- asNamespace("INLA"); tt <- 0
for (fn in c("inla.read.graph", "inla.write.graph")) {
  o <- get(fn, ns); w <- local({ o <- o; function(...) { t0 <- proc.time()[[3]]; on.exit(if (depth == 1) tt <<- tt + proc.time()[[3]] - t0); depth <<- depth + 1; on.exit(depth <<- depth - 1, add = TRUE); o(...) } })
  environment(w) <- list2env(list(o = o), parent = globalenv()); assignInNamespace(fn, w, "INLA")
}
depth <- 0
set.seed(1)
for (k in c(56, 177)) {
  W <- grid_adj(k); nr <- k * k
  d <- data.frame(r = 1:nr, y = rpois(nr, 5))
  tt <- 0
  tot <- system.time(r <- inla(y ~ f(r, model = "besag", graph = W, scale.model = TRUE), family = "poisson", data = d))[["elapsed"]]
  cat(sprintf("besag %d regions: inla() total %.2f s, graph read/write %.2f s (%.0f%%)\n", nr, tot, tt, 100 * tt / tot))
}
