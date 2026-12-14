## Verify finding 3: predictor A / Aext
suppressMessages({library(INLA); library(Matrix); library(fmesher)})
src <- "/Users/haziqj/GitHub/r-inla/.claude/worktrees/r-inla-speed-audit-42a1c5/rinla/R"
e <- new.env(parent = asNamespace("INLA"))
for (f in c("utils.R", "fmesher-io.R", "sm.R")) sys.source(file.path(src, f), envir = e)
wd <- "/private/tmp/claude-501/s/600391098748/scratchpad/audit/verify-write-input/wd"; dir.create(wd, showWarnings = FALSE)
cur <- function(A, dd, m, n) {
  A <- e$inla.sparse.check(A, must.be.squared = FALSE)
  stopifnot(dim(A)[1] == m, dim(A)[2] == n)
  if (any(rowSums(abs(A)) == 0)) stop("zero rows")
  e$inla.write.fmesher.file(A, filename = file.path(dd, "A"))
  Aext <- rbind(cbind(Diagonal(m), -A), cbind(-t(A), t(A) %*% A))
  e$inla.write.fmesher.file(Aext, filename = file.path(dd, "Aext"))
}
new_a <- function(A, dd, m, n, write.Aext = TRUE) {
  if (is.list(A)) stop("list")
  A <- as(as(as(A, "dMatrix"), "generalMatrix"), "CsparseMatrix")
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
  dd <- tempfile("pA", tmpdir = wd); dir.create(dd); gc()
  t <- system.time(err <- tryCatch({f(A, dd, ...); NULL}, error = conditionMessage))[["elapsed"]]
  fs <- list.files(dd, full.names = TRUE)
  out <- lapply(fs, function(p) readBin(p, "raw", file.info(p)$size)); names(out) <- basename(fs)
  unlink(dd, recursive = TRUE); list(t = t, out = out, err = err)
}
cmp <- function(lab, A, m, n) {
  r0 <- run(cur, A, m = m, n = n); r1 <- run(new_a, A, m = m, n = n); r2 <- run(new_a, A, m = m, n = n, write.Aext = FALSE)
  cat(sprintf("%-28s files identical: A=%s Aext=%s err=%s | cur %.3f (a) %.3f x%.2f (b) %.3f x%.1f | Aext %.0f MB %s\n", lab,
              identical(r0$out$A, r1$out$A), identical(r0$out$Aext, r1$out$Aext), identical(r0$err, r1$err),
              r0$t, r1$t, r0$t / r1$t, r2$t, r0$t / r2$t, length(r0$out$Aext) / 2^20, if (!is.null(r0$err)) r0$err else ""))
}
## small edge cases
set.seed(1)
Ad <- matrix(rpois(20, 1), 5, 4); Ad[Ad == 0] <- 0.5
cmp("base dense double", Ad, 5, 4)
storage.mode(Ad) <- "integer"; Ad[Ad == 0] <- 1L; cmp("base dense integer", Ad, 5, 4)
Ana <- Ad * 1.0; Ana[2, 2] <- NA; cmp("base dense with NA", Ana, 5, 4)
cmp("Diagonal ddi", Diagonal(6), 6, 6)
cmp("dsC symmetric", forceSymmetric(Matrix(c(2,1,0,1,2,1,0,1,2), 3, 3, sparse = TRUE)), 3, 3)
Adup <- sparseMatrix(i = c(1, 1, 2, 3), j = c(1, 1, 2, 3), x = c(1, 2, 3, 4), repr = "T"); cmp("dgT with duplicates", Adup, 3, 3)
## realistic stack-like A: spde basis + iid + intercept
for (m in c(1e5, 1e6)) {
  loc <- matrix(runif(2 * m), m, 2)
  mesh <- fm_mesh_2d(loc.domain = matrix(c(0,0,1,0,1,1,0,1), 4, 2, byrow = TRUE), max.edge = c(0.03, 0.1), cutoff = 0.01)
  A0 <- as(cbind(fm_basis(mesh, loc), Diagonal(m), rep(1, m)), "CsparseMatrix")
  cmp(sprintf("stack m=%g dgC", m), A0, m, ncol(A0))
  cmp(sprintf("stack m=%g dgT", m), as(A0, "TsparseMatrix"), m, ncol(A0))
  A1 <- as(cbind(fm_basis(mesh, loc), rep(1, m)), "CsparseMatrix")
  cmp(sprintf("spde+int m=%g dgC", m), A1, m, ncol(A1))
}
