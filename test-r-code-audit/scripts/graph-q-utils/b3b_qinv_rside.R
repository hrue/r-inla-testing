source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/graph-q-utils/common.R")
Q <- INLA:::inla.rw1(10) + Diagonal(10) * 1e-3
e <- load_repo("qinv.R")
e$system <- function(...) character(0)
e$inla.read.fmesher.file <- function(...) matrix(0)
Rprof(tf <- tempfile(), interval = 0.002)
for (r in 1:100) e$inla.qinv(Q)
Rprof(NULL)
s <- summaryRprof(tf)$by.total
print(head(s[, c("total.time", "self.time")], 30))
ns <- asNamespace("INLA")
st <- function(expr, reps = 200) { expr <- substitute(expr); system.time(for (r in 1:reps) eval(expr), gcFirst = FALSE)[["elapsed"]] / reps * 1000 }
cat(sprintf("ms/call: inla.set.environment %.3f, inla.run.environment.set %.3f, inla.call.no.remote %.3f, inla.tempdir %.3f, inla.os %.3f, inla.parse.num.threads %.3f, inla.sparse.check %.3f, write.fmesher %.3f, inla.reorderings %.3f\n",
  st(ns$inla.set.environment()), st({env <- ns$inla.run.environment.set(); ns$inla.run.environment.unset(env)}),
  st(ns$inla.call.no.remote()), st(ns$inla.tempdir()), st(ns$inla.os("linux")),
  st(ns$inla.parse.num.threads(inla.getOption("num.threads"))), st(ns$inla.sparse.check(Q)),
  st(ns$inla.write.fmesher.file(ns$inla.sparse.check(Q), filename = tempfile())), st(ns$inla.reorderings())))
