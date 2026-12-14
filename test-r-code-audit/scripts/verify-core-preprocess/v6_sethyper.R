source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/verify-core-preprocess/loader.R")
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/verify-core-preprocess/patch_lib.R")
e0 <- load_src()
e4 <- load_src(); patch_P4(e4)
mm <- e0$inla.models()
## identity for all pairs, first and cached call
n_ok <- 0; n_err <- 0; bad <- character()
for (s in names(mm)) for (m in names(mm[[s]])) {
  a <- tryCatch(suppressWarnings(e0$inla.set.hyper(m, s)), error = function(err) structure(conditionMessage(err), class = "err"))
  b1 <- tryCatch(suppressWarnings(e4$inla.set.hyper(m, s)), error = function(err) structure(conditionMessage(err), class = "err"))
  b2 <- tryCatch(suppressWarnings(e4$inla.set.hyper(m, s)), error = function(err) structure(conditionMessage(err), class = "err"))
  if (identical(a, b1) && identical(a, b2)) { if (inherits(a, "err")) n_err <- n_err + 1 else n_ok <- n_ok + 1 } else bad <- c(bad, paste(s, m))
}
cat("pairs identical:", n_ok, " identical errors:", n_err, " mismatches:", length(bad), paste(bad, collapse = ", "), "\n")
## variants of model spelling
for (m in c("IID", "i.i.d", "rw_1", "rw1")) cat(m, identical(e0$inla.set.hyper(m, "latent"), e4$inla.set.hyper(m, "latent")), "\n")
## non-default hyper goes through slow path
h <- list(prec = list(prior = "pc.prec", param = c(1, 0.01)))
cat("non-default:", identical(e0$inla.set.hyper("iid", "latent", hyper = h), e4$inla.set.hyper("iid", "latent", hyper = h)), "\n")
## mutation safety: modifying returned list doesn't poison cache
x <- e4$inla.set.hyper("iid", "latent"); x$theta$initial <- 99
cat("cache unpoisoned:", identical(e4$inla.set.hyper("iid", "latent"), e0$inla.set.hyper("iid", "latent")), "\n")
library(microbenchmark)
print(microbenchmark(
  lp_cur = e0$inla.set.hyper("lp.scale", "lp.scale"), lp_new = e4$inla.set.hyper("lp.scale", "lp.scale"),
  scopy_cur = e0$inla.set.hyper("scopy", "latent"), scopy_new = e4$inla.set.hyper("scopy", "latent"),
  iid_cur = e0$inla.set.hyper("iid", "latent"), iid_new = e4$inla.set.hyper("iid", "latent"),
  gauss_cur = e0$inla.set.hyper("gaussian", "likelihood"), gauss_new = e4$inla.set.hyper("gaussian", "likelihood"),
  f_cur = e0$f(i, model = "iid"), f_new = e4$f(i, model = "iid"),
  times = 50), signif = 3)
## count set.hyper calls in one f() and inla()
cnt <- 0; tr <- e0$inla.set.hyper
assign("inla.set.hyper", function(...) { cnt <<- cnt + 1; tr(...) }, envir = e0)
invisible(e0$f(i, model = "iid")); cat("set.hyper calls per f(iid):", cnt, "\n")
