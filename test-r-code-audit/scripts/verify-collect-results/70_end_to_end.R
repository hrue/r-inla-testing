################################################################################
#
# End to end: inla.collect.results, repo vs all confirmed changes, on the fits
#
################################################################################

## ----- Configuration ----------------------------------------------------------
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/verify-collect-results/common.R")
adir <- "/private/tmp/claude-501/s/600391098748/scratchpad/audit/collect-results"
pe <- new.env(); sys.source(file.path(adir, "proposed.R"), envir = pe)
ce <- new.env(); sys.source(file.path(adir, "collect.results.patched.R"), envir = ce)
env_new <- function(fns = ls(pe)) {
  e <- load_repo()
  for (nm in ls(ce)) if (is.function(ce[[nm]])) swap(e, nm, ce[[nm]])
  ## the patched collectors need the template and the colnames argument
  for (nm in union(fns, c("inla.sparse.template", "inla.sparse.fill", "inla.interpret.vector.list"))) swap(e, nm, pe[[nm]])
  e
}
strip <- function(r) { r$misc$to.theta <- r$misc$from.theta <- NULL; r }
times <- readRDS(file.path(vdir, "fit_times.rds"))
e0 <- load_repo(); e1 <- env_new()
for (k in c("A", "B")) {
  rd <- if (k == "A") rdA else rdB
  r0 <- e0$inla.collect.results(rd); r1 <- e1$inla.collect.results(rd)
  ok <- identical(strip(r0), strip(r1))
  t0 <- med(e0$inla.collect.results(rd), 5); t1 <- med(e1$inla.collect.results(rd), 5)
  tinst <- med(INLA::inla.collect.results(rd), 5)
  tot <- times[[paste0("cpu", k)]]
  cat(sprintf("fit%s identical=%s | installed %.3f s | repo %.3f s | all changes %.3f s (%.2fx) | saving %.3f s = %.1f%% of inla() total %.1f s (Post %.2f s)\n",
    k, ok, tinst, t0, t1, t0 / t1, t0 - t1, 100 * (t0 - t1) / tot[["Total"]], tot[["Total"]], tot[["Post"]]))
}
