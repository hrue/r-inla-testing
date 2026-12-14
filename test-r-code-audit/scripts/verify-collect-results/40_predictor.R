################################################################################
#
# Finding predictor-summary-assembly: inla.collect.predictor summary building
#
################################################################################

## ----- Configuration ----------------------------------------------------------
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/verify-collect-results/common.R")
adir <- "/private/tmp/claude-501/s/600391098748/scratchpad/audit/collect-results"
pe <- new.env(); sys.source(file.path(adir, "proposed.R"), envir = pe)
ce <- new.env(); sys.source(file.path(adir, "collect.results.patched.R"), envir = ce)
## Reader + list fixes only (old summary assembly, old inla.interpret.vector)
env_rl <- function() {
  e <- load_repo()
  for (nm in c("inla.collect.predictor", "inla.collect.random", "inla.collect.lincomb",
               "inla.collect.spde2.blc", "inla.collect.spde3.blc")) swap(e, nm, ce[[nm]])
  for (nm in c("inla.read.binary.file", "inla.interpret.vector.list")) swap(e, nm, pe[[nm]])
  e
}
## Plus the proposed predictor summary (keeps repo inla.interpret.vector)
env_all <- function() {
  e <- env_rl()
  for (nm in c("inla.collect.predictor", "inla.collect.summary.columns", "inla.interpret.vector.values"))
    swap(e, nm, pe[[nm]])
  e
}
e0 <- load_repo(); e1 <- env_rl(); e2 <- env_all()

## ----- Real fits ---------------------------------------------------------------
for (rd in c(fitA = rdA, fitB = rdB)) {
  p0 <- e0$inla.collect.predictor(rd); p1 <- e1$inla.collect.predictor(rd); p2 <- e2$inla.collect.predictor(rd)
  cat("identical repo/rl/all:", identical(p0, p1), identical(p0, p2), "\n")
  t0 <- med(e0$inla.collect.predictor(rd), 5); t1 <- med(e1$inla.collect.predictor(rd), 5); t2 <- med(e2$inla.collect.predictor(rd), 5)
  cat(sprintf("%s collect.predictor: repo %.3f s | reader+list %.3f s | +summary %.3f s (incremental %.2fx, saving %.3f s)\n",
    basename(dirname(dirname(rd))), t0, t1, t2, t1 / t2, t1 - t2))
}

## ----- Edge cases via synthetic predictor directories ----------------------------
wr <- function(x, f) { con <- file(f, "wb"); writeBin(as.double(x), con); close(con) }
mk_dir <- function(d, n, nA = 0, mode = TRUE, cdf = FALSE, user = TRUE, Ntot_extra = 0) {
  unlink(d, recursive = TRUE)
  for (sub in c("predictor", if (user) "predictor-user-scale")) {
    s <- file.path(d, sub); dir.create(s, recursive = TRUE)
    N <- n + nA + Ntot_extra
    wr(as.vector(rbind(seq_len(N) - 1, rnorm(N), runif(N))), file.path(s, "summary.dat"))
    p <- c(0.025, 0.5, 0.975)
    wr(as.vector(rbind(seq_len(N) - 1, 3, p[1], rnorm(N), p[2], rnorm(N), p[3], rnorm(N))), file.path(s, "quantiles.dat"))
    if (mode) wr(as.vector(rbind(seq_len(N) - 1, 1, 0.5, rnorm(N))), file.path(s, "mode.dat"))
    if (cdf) wr(as.vector(rbind(seq_len(N) - 1, 2, -1, runif(N), 1, runif(N))), file.path(s, "cdf.dat"))
    if (sub == "predictor") wr(as.vector(rbind(seq_len(N) - 1, runif(N))), file.path(s, "symmetric-kld.dat"))
    wr(unlist(lapply(seq_len(N), function(k) c(k - 1, 5, rbind(sort(rnorm(5)), runif(5))))), file.path(s, "marginal-densities.dat"))
    ## size.dat as written by C: n, N, Ntotal, ngroup, nrep
    wr(c(n, n, n + nA + Ntot_extra, 1, if (nA > 0) 2 else 1), file.path(s, "size.dat"))
  }
}
tmp <- file.path(vdir, "tmp_pred")
cases <- list(
  n1 = list(n = 1), n2 = list(n = 2), Acase = list(n = 7, nA = 3), nomode_cdf = list(n = 5, mode = FALSE, cdf = TRUE),
  nouser = list(n = 4, user = FALSE), n100 = list(n = 100), Ntot_gt_n = list(n = 5, Ntot_extra = 2, user = FALSE), Ntot_gt_n_user = list(n = 5, Ntot_extra = 2)
)
set.seed(4)
for (nm in names(cases)) {
  do.call(mk_dir, c(list(d = tmp), cases[[nm]]))
  a <- tryCatch(e0$inla.collect.predictor(tmp), error = function(e) paste("ERR", conditionMessage(e)))
  b <- tryCatch(e2$inla.collect.predictor(tmp), error = function(e) paste("ERR", conditionMessage(e)))
  cat(sprintf("%-11s identical=%s\n", nm, identical(a, b)))
  if (!identical(a, b)) { print(all.equal(a, b)); str(a$summary.linear.predictor); str(b$summary.linear.predictor); str(a$summary.fitted.values); str(b$summary.fitted.values) }
}
