################################################################################
#
# Benchmark inla.make.lincombs() with 5000 rows: repository version versus
# lincomb_new.R, for sparse, dense and vector arguments, with identical()
# checks (including empty sparse rows and a one-column dense matrix).
#
################################################################################

## ----- Configuration ----------------------------------------------------------
suppressPackageStartupMessages({
  library(INLA)
  library(Matrix)
})
out_dir <- "/private/tmp/claude-501/s/600391098748/scratchpad/audit/posterior-sampling"
repo_r <- "/Users/haziqj/GitHub/r-inla/.claude/worktrees/r-inla-speed-audit-42a1c5/rinla/R"
e_old <- new.env(parent = asNamespace("INLA"))
sys.source(file.path(repo_r, "lincomb.R"), envir = e_old)
e_new <- new.env(parent = asNamespace("INLA"))
sys.source(file.path(out_dir, "lincomb_new.R"), envir = e_new)
set.seed(1)
n <- as.integer(commandArgs(TRUE)[1]); if (is.na(n)) n <- 5000L

## ----- Inputs -----------------------------------------------------------------
## sparse "A matrix" (10 non-zeros per row, some rows empty)
ii <- rep(seq_len(n), each = 10)
jj <- sample(2000, 10 * n, replace = TRUE)
A_sp <- sparseMatrix(i = ii, j = jj, x = runif(10 * n), dims = c(n, 2000))
A_sp[sample(n, 50), ] <- 0
A_sp <- drop0(A_sp)
X_dense <- matrix(rnorm(n * 30), n, 30, dimnames = list(NULL, paste0("c", 1:30)))
X_dense[sample(length(X_dense), 2000)] <- 0
X_dense[sample(length(X_dense), 100)] <- NA
X_one <- matrix(rnorm(n), n, 1, dimnames = list(NULL, "only"))
intercept <- rep(1, n)
z <- rnorm(n)
z[3] <- NA

## ----- Benchmarks -------------------------------------------------------------
run <- function(label, expr_old, expr_new) {
  t_old <- system.time(r_old <- expr_old)[["elapsed"]]
  t_new <- system.time(r_new <- expr_new)[["elapsed"]]
  cat(sprintf("%-26s old %6.2f s  new %5.2f s  ratio %6.1fx  identical=%s\n",
              label, t_old, t_new, t_old / t_new, identical(r_old, r_new)))
}
run("sparse A + intercept",
    e_old$inla.make.lincombs("(Intercept)" = intercept, spatial = A_sp),
    e_new$inla.make.lincombs("(Intercept)" = intercept, spatial = A_sp))
run("dense 30 cols + vector",
    e_old$inla.make.lincombs("(Intercept)" = intercept, z = z, X = X_dense),
    e_new$inla.make.lincombs("(Intercept)" = intercept, z = z, X = X_dense))
run("one-col matrix",
    e_old$inla.make.lincombs(X = X_one),
    e_new$inla.make.lincombs(X = X_one))
run("vectors only",
    e_old$inla.make.lincombs("(Intercept)" = intercept, z = z),
    e_new$inla.make.lincombs("(Intercept)" = intercept, z = z))
