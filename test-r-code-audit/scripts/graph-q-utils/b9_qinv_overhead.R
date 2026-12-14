## Per-call overhead of inla.qinv on a tiny matrix: current vs leaner wrapper
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/graph-q-utils/common.R")
old <- load_repo("qinv.R")
new <- load_repo("qinv.R")
sys.source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/graph-q-utils/new_qinv.R", envir = new)
Q <- INLA:::inla.rw1(50) + Diagonal(50) * 1e-3
constr <- list(A = matrix(1, 1, 50), e = 0)
st <- function(expr) system.time(expr, gcFirst = FALSE)[["elapsed"]]
reps <- 15
r0 <- old$inla.qinv(Q, constr = constr); r1 <- new$inla.qinv(Q, constr = constr)
stopifnot(identical(r0, r1))
t0 <- st(for (r in 1:reps) old$inla.qinv(Q, constr = constr)) / reps
t1 <- st(for (r in 1:reps) new$inla.qinv(Q, constr = constr)) / reps
t0b <- st(for (r in 1:reps) old$inla.qinv(Q, constr = constr)) / reps
t1b <- st(for (r in 1:reps) new$inla.qinv(Q, constr = constr)) / reps
cat(sprintf("per call: old %.3f s, new %.3f s (repeat: old %.3f, new %.3f); ratio %.2f\n",
            t0, t1, t0b, t1b, (t0 + t0b) / (t1 + t1b)))
