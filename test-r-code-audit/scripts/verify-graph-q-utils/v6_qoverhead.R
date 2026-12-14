## Verify finding 8: per-call R-side overhead of inla.qinv and friends
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/verify-graph-q-utils/common.R")
ns <- asNamespace("INLA")
mb <- function(expr, reps = 20) {
  e <- substitute(expr); pf <- parent.frame()
  system.time(for (r in seq_len(reps)) eval(e, pf))[["elapsed"]] / reps * 1000
}
cat(sprintf("inla.os('mac')        %.2f ms\n", mb(INLA:::inla.os("mac"))))
cat(sprintf("inla.os('linux')      %.2f ms\n", mb(INLA:::inla.os("linux"))))
cat(sprintf("inla.os('mac.arm64')  %.2f ms\n", mb(INLA:::inla.os("mac.arm64"))))
cat(sprintf("inla.os.type()        %.2f ms\n", mb(INLA:::inla.os.type())))
cat(sprintf("inla.set.environment  %.2f ms\n", mb(INLA:::inla.set.environment())))
cat(sprintf("inla.getOption('num.threads') %.2f ms\n", mb(inla.getOption("num.threads"))))
cat(sprintf("detectCores(all.tests=TRUE, logical=FALSE) %.2f ms\n", mb(parallel::detectCores(all.tests = TRUE, logical = FALSE))))
cat(sprintf("parse.num.threads x2  %.2f ms\n", mb({INLA:::inla.parse.num.threads("2:1"); INLA:::inla.parse.num.threads("2:1")})))
## qinv per call, installed vs repo vs proposed
old <- load_repo("qinv.R")
new <- load_repo("qinv.R", extra = file.path(aud, "new_qinv.R"))
Q <- inla.as.sparse(INLA:::inla.rw1(50) + Diagonal(50) * 1e-3)
constr <- list(A = matrix(1, 1, 50), e = 0)
r0 <- old$inla.qinv(Q, constr = constr); r1 <- new$inla.qinv(Q, constr = constr)
cat("identical:", identical(r0, r1), "\n")
reps <- 12
for (rep in 1:2) {
  t0 <- mb(old$inla.qinv(Q, constr = constr), reps)
  t1 <- mb(new$inla.qinv(Q, constr = constr), reps)
  ti <- mb(inla.qinv(Q, constr = constr), reps)
  cat(sprintf("per call ms: repo %.0f  proposed %.0f  installed %.0f\n", t0, t1, ti))
}
## count system() calls made by one inla() call (macOS: sw_vers etc)
cnt <- new.env(); cnt$n <- 0; cnt$cmds <- character()
trace("system", tracer = quote({cnt$n <- cnt$n + 1; cnt$cmds <- c(cnt$cmds, substr(command, 1, 40))}),
      print = FALSE, where = baseenv())
set.seed(1)
d <- data.frame(y = rnorm(100), x = rnorm(100))
t <- system.time(r <- inla(y ~ x, data = d))[["elapsed"]]
untrace("system", where = baseenv())
cat(sprintf("simple inla() call: %.2f s elapsed, %d system() calls\n", t, cnt$n))
print(sort(table(cnt$cmds), decreasing = TRUE))
