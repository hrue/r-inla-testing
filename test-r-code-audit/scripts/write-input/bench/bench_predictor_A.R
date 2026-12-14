## Benchmark: inla.predictor.section A/Aext handling.
## current: inla.sparse.check() (-> dgT), write A (dgT -> dgC -> dgT again), build Aext from
##          dgT blocks with t(A) %*% A, write Aext (-> dgT).
## proposed (a): keep A in CsparseMatrix form for the algebra and use crossprod(A); write
##          through the same writer so files are byte-identical.
## proposed (b): additionally skip building/writing Aext when inla.mode == "compact"
##          (the C program only reads Aext in classic mode; see inlaprog/src/inla.c:6043
##          vs inla-classic.c:69).
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/write-input/common.R")
suppressMessages(library(fmesher))
e <- load_repo(c("utils.R", "sections.R", "fmesher-io.R", "sm.R"))
args <- commandArgs(TRUE)
m <- if (length(args)) as.numeric(args[1]) else 1e6

set.seed(1)
loc <- matrix(runif(2 * m), m, 2)
mesh <- fm_mesh_2d(loc.domain = matrix(c(0,0,1,0,1,1,0,1), 4, 2, byrow = TRUE), max.edge = c(0.03, 0.1), cutoff = 0.01)
A0 <- cbind(fm_basis(mesh, loc), Diagonal(m), rep(1, m))   # spde + iid-type effect + intercept
A0 <- as(A0, "CsparseMatrix")
n <- ncol(A0)
cat(sprintf("A: %d x %d, nnz %d (%s)\n", m, n, length(A0@x), class(A0)))

## ----- current code, extracted from inla.predictor.section -------------------
cur <- function(A, dd) {
    A <- e$inla.sparse.check(A, must.be.squared = FALSE)
    stopifnot(dim(A)[1] == m, dim(A)[2] == n)
    if (any(rowSums(abs(A)) == 0)) stop("zero rows")
    e$inla.write.fmesher.file(A, filename = file.path(dd, "A"))
    Aext <- rbind(cbind(Diagonal(m), -A), cbind(-t(A), t(A) %*% A))
    e$inla.write.fmesher.file(Aext, filename = file.path(dd, "Aext"))
}
## ----- proposed (a) ----------------------------------------------------------
new_a <- function(A, dd, write.Aext = TRUE) {
    A <- as(as(as(A, "dMatrix"), "generalMatrix"), "CsparseMatrix")  # canonical, unique
    stopifnot(dim(A)[1] == m, dim(A)[2] == n)
    if (any(rowSums(abs(A)) == 0)) stop("zero rows")
    e$inla.write.fmesher.file(A, filename = file.path(dd, "A"))
    if (write.Aext) {
        tA <- t(A)
        Aext <- rbind(cbind(Diagonal(m), -A), cbind(-tA, tA %*% A))
        e$inla.write.fmesher.file(Aext, filename = file.path(dd, "Aext"))
    }
}
run <- function(f, A, ...) {
  dd <- tempfile("pA", tmpdir = wd_root); dir.create(dd)
  gc()
  t <- system.time(f(A, dd, ...))[["elapsed"]]
  out <- lapply(list.files(dd, full.names = TRUE), function(p) readBin(p, "raw", file.info(p)$size))
  names(out) <- list.files(dd)
  unlink(dd, recursive = TRUE)
  list(t = t, out = out)
}
for (Ain in list(dgC = A0, dgT = as(A0, "TsparseMatrix"))) {
  r0 <- run(cur, Ain); r1 <- run(new_a, Ain); r2 <- run(new_a, Ain, write.Aext = FALSE)
  r0 <- run(cur, Ain); r1 <- run(new_a, Ain); r2 <- run(new_a, Ain, write.Aext = FALSE)
  stopifnot(identical(r0$out$A, r1$out$A), identical(r0$out$Aext, r1$out$Aext), identical(r0$out$A, r2$out$A))
  cat(sprintf("input %s: current %.3f s | (a) dgC algebra %.3f s (x%.1f) | (b) no Aext %.3f s (x%.1f) | files identical: TRUE | Aext file %.0f MB\n",
              class(Ain), r0$t, r1$t, r0$t / r1$t, r2$t, r0$t / r2$t, length(r0$out$Aext) / 2^20))
}
## does crossprod() give identical values? (it returns a dsCMatrix)
tA <- t(A0)
cp <- as(as(crossprod(A0), "generalMatrix"), "CsparseMatrix")
mm <- tA %*% A0
cat("crossprod identical to t(A) %*% A:", identical(cp@x, mm@x) && identical(cp@i, mm@i), " all.equal:", isTRUE(all.equal(cp, mm)), "\n")
print(system.time(crossprod(A0))); print(system.time(tA %*% A0))
