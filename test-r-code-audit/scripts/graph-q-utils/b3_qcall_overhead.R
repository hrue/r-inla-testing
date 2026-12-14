## Fixed cost of one shell-out to the inla binary in inla.qinv / inla.qsolve /
## inla.qsample on a tiny matrix (so the C work itself is negligible)
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/graph-q-utils/common.R")
Q <- INLA:::inla.rw1(10) + Diagonal(10) * 1e-3
B <- matrix(1, 10, 1)
st <- function(expr) system.time(expr, gcFirst = FALSE)[["elapsed"]]
reps <- 10
t.qinv <- st(for (r in 1:reps) inla.qinv(Q)) / reps
t.qsolve <- st(for (r in 1:reps) inla.qsolve(Q, B)) / reps
t.qsample <- st(for (r in 1:reps) inla.qsample(1, Q)) / reps
t.true <- st(for (r in 1:reps) system("true")) / reps
t.ver <- st(for (r in 1:reps) system(paste(shQuote(INLA:::inla.call.no.remote()), "-V"), intern = TRUE, ignore.stderr = TRUE)) / reps
cat(sprintf("per call: qinv %.3f s, qsolve %.3f s, qsample %.3f s, bare inla.run -V %.3f s, system('true') %.4f s\n",
            t.qinv, t.qsolve, t.qsample, t.ver, t.true))
## breakdown of R-side work inside inla.qinv excluding the system() call
e <- load_repo("qinv.R")
e$system <- function(...) character(0)
e$inla.read.fmesher.file <- function(...) matrix(0)
t.r <- st(for (r in 1:reps) e$inla.qinv(Q)) / reps
cat(sprintf("R-side cost of inla.qinv without the binary: %.4f s\n", t.r))
