source("load_repo.R")
source("patches.R")
e0 <- load_repo(); e1 <- apply_patches(load_repo())
mm <- e0$inla.models()
for (sec in names(mm)) for (mod in names(mm[[sec]])) {
  a <- tryCatch(e0$inla.model.properties(mod, sec), error = function(err) "ERR", warning = function(w) "WARN")
  b <- tryCatch(e1$inla.model.properties(mod, sec), error = function(err) "ERR", warning = function(w) "WARN")
  if (!identical(a, b)) { cat("MP", sec, mod, "\n"); str(a, max.level = 1); str(b, max.level = 1) }
  a <- tryCatch(e0$inla.set.hyper(mod, sec), error = function(err) "ERR", warning = function(w) "WARN")
  b <- tryCatch(e1$inla.set.hyper(mod, sec), error = function(err) "ERR", warning = function(w) "WARN")
  if (!identical(a, b)) { cat("SH", sec, mod, "\n"); str(a, max.level = 1); str(b, max.level = 1) }
}
