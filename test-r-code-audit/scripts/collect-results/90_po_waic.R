## Benchmark: po.dat is read and parsed twice (inla.collect.po + inla.collect.waic)
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/collect-results/common.R")
e <- load_repo_c(); p <- load_new_c()
make_po_dir <- function(n) {
  d <- file.path(scratch, "synth", sprintf("po_%d", n)); dir.create(file.path(d, "po"), recursive = TRUE, showWarnings = FALSE)
  f <- file.path(d, "po", "po.dat")
  if (!file.exists(f)) { set.seed(1); po <- runif(n); po[sample(n, 10)] <- NaN
    writeBin(c(n, as.vector(rbind(0:(n - 1), po, runif(n) / 10))), f) }
  d
}
## proposed: parse once, return both
po_waic_new <- function(results.dir) {
  sep <- .Platform$file.sep
  fnm <- paste0(results.dir, sep, "po", sep, "po.dat")
  if (!file.exists(fnm)) return(list(po = list(po = NULL), waic = NULL))
  xx <- inla.read.binary.file(fnm)   # NaN already mapped to NA
  n <- xx[1L]
  dim(xx) <- NULL
  M <- matrix(xx[-1L], nrow = 3L)
  po.res <- rep(NA_real_, n); po2.res <- rep(NA_real_, n)
  idx <- M[1L, ] + 1L
  po.res[idx] <- M[2L, ]; po2.res[idx] <- M[3L, ]
  list(po = list(po = po.res),
       waic = list(waic = -2 * (sum(log(po.res), na.rm = TRUE) - sum(po2.res, na.rm = TRUE)),
                   p.eff = sum(po2.res, na.rm = TRUE),
                   local.waic = -2 * (log(po.res) - po2.res),
                   local.p.eff = po2.res))
}
environment(po_waic_new) <- p
old <- function(d) list(po = e$inla.collect.po(d), waic = e$inla.collect.waic(d))
for (n in c(1e5L, 1e6L)) {
  d <- make_po_dir(n)
  stopifnot(identical(old(d), po_waic_new(d)))
  fmt(sprintf("po+waic n=%d", n), tm(old(d), 5), tm(po_waic_new(d), 5))
}
