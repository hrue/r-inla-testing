## inla.rgeneric.q(rmodel, "graph") for n where n^2 exceeds the integer range
source("helpers.R")
e <- new.env(parent = asNamespace("INLA"))
sys.source(file.path(repo, "rgeneric.R"), envir = e)
sys.source(file.path(repo, "sm.R"), envir = e)
for (n in c(46340L, 46341L, 1e5L)) {
  rm <- e$inla.rgeneric.define(e$inla.rgeneric.ar1.model, n = n)
  r <- try(e$inla.rgeneric.q(rm, "graph"), silent = TRUE)
  cat(sprintf("n = %d: %s\n", n, if (inherits(r, "try-error")) paste("ERROR:", conditionMessage(attr(r, "condition"))) else "ok"))
}
