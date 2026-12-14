## Benchmark P1-P4: session caches for detectCores, inla.os, trimmed model
## names and default hyperparameters. Checks identical() outputs.
source("load_repo.R")
source("patches.R")
library(microbenchmark)
e0 <- load_repo()            # current repo code
e1 <- apply_patches(load_repo())  # patched
invisible(e0$inla.models()); invisible(e1$inla.models())

## ---- correctness ----
stopifnot(identical(e0$inla.getOption(), e1$inla.getOption()))
stopifnot(identical(e0$inla.getOption(), e1$inla.getOption()))  # second (cached) call
for (ty in c("linux", "mac", "mac.arm64", "windows", "else")) {
  stopifnot(identical(e0$inla.os(ty), e1$inla.os(ty)), identical(e0$inla.os(ty), e1$inla.os(ty)))
}
stopifnot(identical(e0$inla.os.type(), e1$inla.os.type()))
mm <- e0$inla.models()
n.mp <- 0; n.sh <- 0; n.sh.err <- 0
reset_status <- function() { env <- INLA::inla.get.inlaEnv(); rm(list = grep("^processed.status.for.model", ls(env), value = TRUE), envir = env) }
for (sec in names(mm)) for (mod in names(mm[[sec]])) {
  reset_status()
  a <- tryCatch(e0$inla.model.properties(mod, sec), error = function(err) "ERR", warning = function(w) "WARN")
  reset_status()
  b <- tryCatch(e1$inla.model.properties(mod, sec), error = function(err) "ERR", warning = function(w) "WARN")
  stopifnot(identical(a, b)); n.mp <- n.mp + 1
  reset_status()
  a <- tryCatch(e0$inla.set.hyper(mod, sec), error = function(err) "ERR", warning = function(w) "WARN")
  reset_status()
  b <- tryCatch(e1$inla.set.hyper(mod, sec), error = function(err) "ERR", warning = function(w) "WARN")
  b2 <- tryCatch(e1$inla.set.hyper(mod, sec), error = function(err) "ERR", warning = function(w) "WARN")
  a2 <- tryCatch(e0$inla.set.hyper(mod, sec), error = function(err) "ERR", warning = function(w) "WARN")
  stopifnot(identical(a, b), identical(a2, b2)); n.sh <- n.sh + 1; n.sh.err <- n.sh.err + identical(a, "ERR")
}
## unknown names / case / separators
for (mod in c("GAUSSIAN", "pc.prec", "Rw_2", "nosuchmodel", "T", "expression: return(0)")) for (sec in c("likelihood", "latent", "prior")) {
  a <- tryCatch(e0$inla.model.properties(mod, sec, stop.on.error = FALSE), error = function(err) conditionMessage(err))
  b <- tryCatch(e1$inla.model.properties(mod, sec, stop.on.error = FALSE), error = function(err) conditionMessage(err))
  stopifnot(identical(a, b))
}
## non-default hyper goes through the original path
h <- list(prec = list(prior = "pc.prec", param = c(1, 0.01)))
stopifnot(identical(e0$inla.set.hyper("iid", "latent", hyper = h), e1$inla.set.hyper("iid", "latent", hyper = h)))
cat("identical: getOption, inla.os (all types),", n.mp, "model.properties,", n.sh, "set.hyper (", n.sh.err, "error cases )\n")

## ---- speed ----
res <- summary(microbenchmark(
  getOption_cur = e0$inla.getOption("num.threads"),
  getOption_new = e1$inla.getOption("num.threads"),
  os_linux_cur = e0$inla.os("linux"),
  os_linux_new = e1$inla.os("linux"),
  mp_lik_cur = e0$inla.model.properties("gaussian", "likelihood"),
  mp_lik_new = e1$inla.model.properties("gaussian", "likelihood"),
  mp_lat_cur = e0$inla.model.properties("iid", "latent"),
  mp_lat_new = e1$inla.model.properties("iid", "latent"),
  hyper_lp_cur = e0$inla.set.hyper("lp.scale", "lp.scale"),
  hyper_lp_new = e1$inla.set.hyper("lp.scale", "lp.scale"),
  hyper_scopy_cur = e0$inla.set.hyper("scopy", "latent"),
  hyper_scopy_new = e1$inla.set.hyper("scopy", "latent"),
  f_iid_cur = e0$f(i, model = "iid"),
  f_iid_new = e1$f(i, model = "iid"),
  times = 50), unit = "ms")
print(res[, c("expr", "min", "median", "mean")])
