## Verify finding 7: fixed-effect column writes
suppressMessages({library(INLA); library(Matrix)})
src <- "/Users/haziqj/GitHub/r-inla/.claude/worktrees/r-inla-speed-audit-42a1c5/rinla/R"
e <- new.env(parent = asNamespace("INLA"))
for (f in c("utils.R", "fmesher-io.R", "sm.R")) sys.source(file.path(src, f), envir = e)
wd <- "/private/tmp/claude-501/s/600391098748/scratchpad/audit/verify-write-input/wd"; dir.create(wd, showWarnings = FALSE)
set.seed(1); n <- 1e6
d <- data.frame(x1 = rnorm(n), x2 = rnorm(n), x3 = rnorm(n), fac = factor(sample(letters[1:10], n, TRUE)))
mm <- MatrixModels::model.Matrix(~ x1 + x2 + x3 + fac, data = d, sparse = TRUE)
indN <- seq(0L, n - 1L)
cur <- function(dd) for (i in 1:ncol(mm)) {
  fixed.eff <- cbind(indN, as.numeric(mm[, i])); fixed.eff <- fixed.eff[!is.na(fixed.eff[, 2]), , drop = FALSE]
  e$inla.write.fmesher.file(as.matrix(fixed.eff), filename = file.path(dd, i))
}
new <- function(dd) { is.csc <- is(mm, "dgCMatrix"); for (i in 1:ncol(mm)) {
  if (is.csc) { x <- numeric(n); k <- seq.int(mm@p[i] + 1L, length.out = mm@p[i + 1L] - mm@p[i]); x[mm@i[k] + 1L] <- mm@x[k] } else x <- as.numeric(mm[, i])
  ok <- !is.na(x); fixed.eff <- if (all(ok)) cbind(indN, x) else cbind(indN[ok], x[ok])
  e$inla.write.fmesher.file(fixed.eff, filename = file.path(dd, i))
} }
run <- function(f) { dd <- tempfile(tmpdir = wd); dir.create(dd); gc(); t <- system.time(f(dd))[["elapsed"]]
  out <- lapply(1:ncol(mm), function(i) readBin(file.path(dd, i), "raw", file.info(file.path(dd, i))$size)); unlink(dd, recursive = TRUE); list(t = t, out = out) }
r <- list(); for (v in c("cur", "new", "cur", "new")) r[[length(r) + 1]] <- run(get(v))
cat(sprintf("n=1e6, %d cols: cur %.3f / %.3f  new %.3f / %.3f  identical=%s\n", ncol(mm), r[[1]]$t, r[[3]]$t, r[[2]]$t, r[[4]]$t, identical(r[[1]]$out, r[[2]]$out)))
cat("class:", class(mm), " is dgC:", is(mm, "dgCMatrix"), "\n")
print(system.time(for (i in 1:ncol(mm)) as.numeric(mm[, i])))
