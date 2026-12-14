## Benchmark: writing fixed-effect columns and f() covariate files (inla.R).
## (1) fixed effects, inla.R:1407-1433: current extracts each column with the S4
##     `[` method of the sparse model matrix, cbind()s, and always copies again with
##     `fixed.eff[!is.na(.), , drop = FALSE]` although NA's were already set to 0.
##     Proposed: read the column straight from the dgCMatrix slots and only subset
##     when there are NA's.
## (2) f() covariates, inla.R:1822-1824 and 1835-1837: the same file is written
##     twice per f() term (the first file is orphaned). Proposed: write it once.
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/write-input/common.R")
e <- load_repo(c("utils.R", "fmesher-io.R"))
args <- commandArgs(TRUE)
n <- if (length(args)) as.numeric(args[1]) else 1e6
set.seed(1)
dat <- data.frame(x1 = rnorm(n), x2 = rnorm(n), x3 = rnorm(n), fac = factor(sample(letters[1:10], n, TRUE)))
mm <- MatrixModels::model.Matrix(~ x1 + x2 + x3 + fac, data = dat, sparse = TRUE)
cat("model matrix:", class(mm), dim(mm), "\n")
indN <- seq(0L, n - 1L)
NPredictor <- n

write_cur <- function(dd) {
    files <- character(ncol(mm))
    for (i in seq_len(ncol(mm))) {
        fixed.eff <- cbind(indN, as.numeric(mm[, i]))
        fixed.eff <- fixed.eff[!is.na(fixed.eff[, 2]), , drop = FALSE]
        files[i] <- e$inla.tempfile(tmpdir = dd)
        e$inla.write.fmesher.file(as.matrix(fixed.eff), filename = files[i])
    }
    files
}
write_new <- function(dd) {
    files <- character(ncol(mm))
    is.csc <- is(mm, "dgCMatrix")
    for (i in seq_len(ncol(mm))) {
        if (is.csc) {
            x <- numeric(NPredictor)
            k <- seq.int(mm@p[i] + 1L, length.out = mm@p[i + 1L] - mm@p[i])
            x[mm@i[k] + 1L] <- mm@x[k]
        } else {
            x <- as.numeric(mm[, i])
        }
        ok <- !is.na(x)
        fixed.eff <- if (all(ok)) cbind(indN, x) else cbind(indN[ok], x[ok])
        files[i] <- e$inla.tempfile(tmpdir = dd)
        e$inla.write.fmesher.file(fixed.eff, filename = files[i])
    }
    files
}
run <- function(f) {
    dd <- tempfile("fx", tmpdir = wd_root); dir.create(dd)
    t <- system.time(fl <- f(dd))[["elapsed"]]
    out <- lapply(fl, function(p) readBin(p, "raw", file.info(p)$size))
    unlink(dd, recursive = TRUE); list(t = t, out = out)
}
run(write_cur); run(write_new)
r0 <- replicate(3, run(write_cur), simplify = FALSE); r1 <- replicate(3, run(write_new), simplify = FALSE)
stopifnot(identical(r0[[1]]$out, r1[[1]]$out))
t0 <- median(sapply(r0, `[[`, "t")); t1 <- median(sapply(r1, `[[`, "t"))
cat(sprintf("fixed effects (%d cols, n=%.0e): current %.3f s, proposed %.3f s, x%.2f, files byte-identical\n", ncol(mm), n, t0, t1, t0 / t1))

## ----- (2) duplicated covariate file -----------------------------------------
cov <- sample(5000L, n, TRUE) - 1L
wr <- function(dd) { f <- e$inla.tempfile(tmpdir = dd); e$inla.write.fmesher.file(as.matrix(cbind(indN, cov)), filename = f) }
dd <- tempfile("cv", tmpdir = wd_root); dir.create(dd)
t2 <- median(replicate(5, system.time({ wr(dd); wr(dd) })[["elapsed"]]))
t1 <- median(replicate(5, system.time(wr(dd))[["elapsed"]]))
unlink(dd, recursive = TRUE)
cat(sprintf("f() covariate file per term (n=%.0e): written twice %.3f s vs once %.3f s; saves %.3f s and %.1f MB per f() term\n",
            n, t2, t1, t2 - t1, 8 * n / 2^20))
