################################################################################
#
# Verification of Top 10 findings 6 to 10 from audit/README.md.
#
# Checks diagnosis, edge-case equivalence of proposed fixes, better fixes, and
# benchmark claims for Findings 6 (binary.R / collect.results.R), 7 (coxph),
# 8 (inla.stack.compress), 9 (inla.make.lincombs), and 10 (marginal.R).
#
################################################################################

## ----- Configuration ---------------------------------------------------------

suppressPackageStartupMessages({
  library(INLA)
  library(Matrix)
  library(microbenchmark)
})

inla.setOption(num.threads = "2:1")
set.seed(20261213L)

check_dir <- "check"
tmp_dir <- file.path(check_dir, "tmp")
dir.create(tmp_dir, recursive = TRUE, showWarnings = FALSE)

make_repo_env <- function(files) {
  e <- new.env(parent = asNamespace("INLA"))
  for (f in files) {
    sys.source(file.path("rinla/R", f), envir = e)
  }
  e
}

## =============================================================================
## Finding 6 --- Binary reader & marginal-list builder
## =============================================================================

cat("\n=== FINDING 6: binary.R & collect.results.R ===\n")

e6 <- make_repo_env(c("binary.R", "collect.results.R"))
e6_new <- make_repo_env(c("binary.R", "collect.results.R"))
sys.source("audit/proposed/collect-results/proposed.R", envir = e6_new)

## 6a. Binary reader: normal, NaN, empty, non-multiple of 8
f_bin1 <- file.path(tmp_dir, "bin1.dat")
v_bin1 <- rnorm(2e6)
writeBin(v_bin1, f_bin1)

f_bin_nan <- file.path(tmp_dir, "bin_nan.dat")
v_nan <- c(1.0, NaN, NA_real_, 2.5, Inf, -Inf)
writeBin(v_nan, f_bin_nan)

f_bin_empty <- file.path(tmp_dir, "bin_empty.dat")
file.create(f_bin_empty)

stopifnot(identical(e6$inla.read.binary.file(f_bin1), e6_new$inla.read.binary.file(f_bin1)))
stopifnot(identical(e6$inla.read.binary.file(f_bin_nan), e6_new$inla.read.binary.file(f_bin_nan)))
stopifnot(identical(e6$inla.read.binary.file(f_bin_empty), e6_new$inla.read.binary.file(f_bin_empty)))
stopifnot(identical(e6$inla.read.binary.file(file.path(tmp_dir, "nope.dat")),
                    e6_new$inla.read.binary.file(file.path(tmp_dir, "nope.dat"))))

t6_rd_cur <- median(microbenchmark(e6$inla.read.binary.file(f_bin1), times = 10L)$time) / 1e6
t6_rd_new <- median(microbenchmark(e6_new$inla.read.binary.file(f_bin1), times = 10L)$time) / 1e6
cat(sprintf(
  "6a readBin (16 MB): cur = %.2f ms, new = %.2f ms (%.1fx); edge cases PASS\n",
  t6_rd_cur, t6_rd_new, t6_rd_cur / t6_rd_new
))

## 6b. inla.interpret.vector.list: regular, irregular, colnames NULL vs c("x","y"), NA np
make_marg_vec <- function(m, nps) {
  out <- vector("list", m)
  for (k in seq_len(m)) {
    np <- nps[k]
    out[[k]] <- c(k - 1, np, rnorm(2L * np))
  }
  unlist(out, use.names = FALSE)
}
xx_reg <- make_marg_vec(50L, rep(21L, 50L))
xx_irr <- make_marg_vec(10L, c(5L, 7L, 5L, 9L, 5L, 5L, 6L, 5L, 8L, 5L))

r_reg_cur <- e6$inla.interpret.vector.list(xx_reg)
r_reg_new <- e6_new$inla.interpret.vector.list(xx_reg)
cat("6b regular (colnames=NULL) identical? ", identical(r_reg_cur, r_reg_new), "\n")

r_reg_cur_cn <- lapply(r_reg_cur, function(x) { colnames(x) <- c("x", "y"); x })
r_reg_new_cn <- e6_new$inla.interpret.vector.list(xx_reg, colnames = c("x", "y"))
cat("6b regular (colnames=x,y) identical?  ", identical(r_reg_cur_cn, r_reg_new_cn), "\n")

r_irr_cur <- e6$inla.interpret.vector.list(xx_irr)
r_irr_new <- e6_new$inla.interpret.vector.list(xx_irr)
cat("6b irregular identical?               ", identical(r_irr_cur, r_irr_new), "\n")

## Check NA in count slot
xx_bad <- xx_reg
xx_bad[2L + 44L] <- NA_real_
res_bad <- tryCatch(e6_new$inla.interpret.vector.list(xx_bad), error = function(e) e$message)
cat("6b NA in count slot (proposed): ", if (is.character(res_bad)) res_bad else "no error", "\n")

## Benchmark interpret.vector.list + colnames on m = 50000, np = 43 (typical predictor)
xx_big <- make_marg_vec(50000L, rep(43L, 50000L))
t6_cur <- system.time({
  rr <- e6$inla.interpret.vector.list(xx_big)
  for (i in seq_along(rr)) colnames(rr[[i]]) <- c("x", "y")
})[["elapsed"]]
t6_new <- system.time({
  rr2 <- e6_new$inla.interpret.vector.list(xx_big, colnames = c("x", "y"))
})[["elapsed"]]

## Better fix test: reshape matrix once, slice contiguous columns
interpret_fast <- function(xx, colnames = NULL) {
  np <- as.integer(xx[2L])
  np2 <- 2L * np + 2L
  m <- length(xx) %/% np2
  dn <- if (is.null(colnames)) NULL else list(NULL, colnames)
  at <- list(dim = c(np, 2L), dimnames = dn)
  dim(xx) <- c(np2, m)
  base <- c(seq.int(3L, np2, by = 2L), seq.int(4L, np2, by = 2L))
  M <- xx[base, , drop = FALSE]
  n2 <- 2L * np
  lapply(seq_len(m), function(k) `attributes<-`(M[, k], at))
}
t6_bet <- system.time({
  rr3 <- interpret_fast(xx_big, colnames = c("x", "y"))
})[["elapsed"]]
stopifnot(identical(rr, rr2), identical(rr, rr3))
cat(sprintf(
  "6b 50k marginals (np=43): cur = %.3f s, proposed = %.3f s (%.1fx), reshape+col = %.3f s (%.1fx)\n",
  t6_cur, t6_new, t6_cur / t6_new, t6_bet, t6_cur / t6_bet
))

## 6c. Sparse template with explicit zeros
i0 <- c(0L, 1L, 0L, 2L)
j0 <- c(0L, 1L, 2L, 2L)
x0 <- c(1.0, 0.0, 0.5, 2.0)
tmpl <- e6_new$inla.sparse.template(i0, j0, 3L)
Q_sp_cur <- sparseMatrix(i = i0, j = j0, x = x0, dims = c(3L, 3L), index1 = FALSE, repr = "C")
Q_sp_new <- e6_new$inla.sparse.fill(tmpl, i0, j0, x0)
cat("6c sparse template (explicit 0) identical? ", identical(Q_sp_cur, Q_sp_new), "\n")

## =============================================================================
## Finding 7 --- coxph data expansion
## =============================================================================

cat("\n=== FINDING 7: expand.dataframe.R ===\n")

e7 <- make_repo_env(c("expand.dataframe.R", "surv.R", "coxph.R"))
e7_new <- make_repo_env(c("expand.dataframe.R", "surv.R", "coxph.R"))
sys.source("audit/proposed/graph-q-utils/new_coxph.R", envir = e7_new)

## 7a. Standard (no subject): truncation, time == 0, single interval, length-1, factor cols
n7 <- 500L
tm7 <- rexp(n7, 0.5)
ev7 <- rbinom(n7, 1L, 0.6)
tr7 <- ifelse(runif(n7) < 0.3, tm7 * runif(n7, 0, 0.8), 0)
df7 <- data.frame(x = rnorm(n7), grp = factor(sample(letters[1:4], n7, replace = TRUE)))
sv7 <- INLA::inla.surv(time = tm7, event = ev7, truncation = tr7)

r7a_cur <- e7$inla.expand.dataframe.1(sv7, df7)
r7a_new <- e7_new$inla.expand.dataframe.1(sv7, df7)
cat("7a standard coxph identical? ", identical(r7a_cur, r7a_new), "\n")

## Edge: time == 0, length-1, single interval (K=1)
sv_1 <- INLA::inla.surv(time = 0, event = 1, truncation = 0)
df_1 <- data.frame(x = 1.5)
r7_1_cur <- e7$inla.expand.dataframe.1(sv_1, df_1, control.hazard = list(n.intervals = 1L, cutpoints = c(0, 5)))
r7_1_new <- e7_new$inla.expand.dataframe.1(sv_1, df_1, control.hazard = list(n.intervals = 1L, cutpoints = c(0, 5)))
cat("7a length-1 time=0 K=1 identical? ", identical(r7_1_cur, r7_1_new), "\n")

## Edge: time outside cutpoints
r7_out_cur <- tryCatch(e7$inla.get.poisson.data.1(c(1, 12), c(0, 0), c(1, 1), c(0, 5, 10)), error = function(e) e$message)
r7_out_new <- tryCatch(e7_new$inla.get.poisson.data.1(c(1, 12), c(0, 0), c(1, 1), c(0, 5, 10)), error = function(e) e$message)
cat("7a time outside cutpoints: cur =", shQuote(r7_out_cur), "| new =", shQuote(r7_out_new), "\n")

## 7b. Subject (recurrent events): 2 covariates, 1 covariate (Bug 6), time-varying covariates
nsub <- 100L
subj <- rep(seq_len(nsub), each = 3L)
tm_s <- as.vector(t(apply(matrix(rexp(3L * nsub, 1), nsub, 3L), 1L, cumsum)))
ev_s <- rbinom(3L * nsub, 1L, 0.7)
df_s2 <- data.frame(x1 = rep(rnorm(nsub), each = 3L), x2 = rep(rnorm(nsub), each = 3L))
df_s1 <- data.frame(x1 = rep(rnorm(nsub), each = 3L))
sv_s <- INLA::inla.surv(time = tm_s, event = ev_s, subject = subj)

r7b_cur <- e7$inla.expand.dataframe.2(sv_s, df_s2)
r7b_new <- e7_new$inla.expand.dataframe.2(sv_s, df_s2)
cat("7b subject 2 covs identical? ", identical(r7b_cur, r7b_new), "\n")

## 1 covariate (Bug 6)
r7b1_cur <- tryCatch(e7$inla.expand.dataframe.2(sv_s, df_s1), error = function(e) e$message)
r7b1_new <- tryCatch(e7_new$inla.expand.dataframe.2(sv_s, df_s1), error = function(e) e$message)
cat("7b subject 1 cov: cur =", shQuote(if (is.character(r7b1_cur)) r7b1_cur else "OK"),
    "| new =", if (is.list(r7b1_new)) "OK" else shQuote(r7b1_new), "\n")

## Time-varying where ALL covariates vary equally (old check misses it!)
df_tv <- data.frame(x1 = c(1, 2, 1, 2), x2 = c(3, 4, 3, 4))
sv_tv <- INLA::inla.surv(time = c(1, 2, 1, 2), event = c(1, 1, 1, 1), subject = c(1, 1, 2, 2))
r7_tv_cur <- tryCatch(e7$inla.expand.dataframe.2(sv_tv, df_tv), error = function(e) e$message)
r7_tv_new <- tryCatch(e7_new$inla.expand.dataframe.2(sv_tv, df_tv), error = function(e) e$message)
cat("7b all-varying covs: cur =", if (is.list(r7_tv_cur)) "ALLOWED (bug)" else shQuote(r7_tv_cur),
    "| new =", if (is.list(r7_tv_new)) "ALLOWED" else shQuote(r7_tv_new), "\n")

## Mixed numeric + character columns with near-equal numbers? Check as.matrix coercion!
df_mix <- data.frame(
  x1 = c(1, 1 + 1e-12, 2, 2),
  lbl = c("a", "a", "b", "b"),
  stringsAsFactors = FALSE
)
r7_mix_cur <- tryCatch(e7$inla.expand.dataframe.2(sv_tv, df_mix), error = function(e) e$message)
r7_mix_new <- tryCatch(e7_new$inla.expand.dataframe.2(sv_tv, df_mix), error = function(e) e$message)
cat("7b mixed num(1 vs 1+1e-12)+char: cur =", if (is.list(r7_mix_cur)) "ALLOWED" else shQuote(r7_mix_cur),
    "| new =", if (is.list(r7_mix_new)) "ALLOWED" else shQuote(r7_mix_new), "\n")

## Benchmarks for Finding 7
n7b <- 50000L
tm7b <- rexp(n7b, 0.5); ev7b <- rbinom(n7b, 1L, 0.6); tr7b <- rep(0, n7b)
cp7b <- seq(0, max(tm7b), length.out = 16L)
t7_1_cur <- system.time(e7$inla.get.poisson.data.1(tm7b, tr7b, ev7b, cp7b))[["elapsed"]]
t7_1_new <- system.time(e7_new$inla.get.poisson.data.1(tm7b, tr7b, ev7b, cp7b))[["elapsed"]]
cat(sprintf(
  "7c get.poisson.data.1 (n=50k): cur = %.3f s, new = %.3f s (%.1fx)\n",
  t7_1_cur, t7_1_new, t7_1_cur / t7_1_new
))

nsub_b <- 4000L
subj_b <- rep(seq_len(nsub_b), each = 3L)
tm_sb <- as.vector(t(apply(matrix(rexp(3L * nsub_b, 1), nsub_b, 3L), 1L, cumsum)))
ev_sb <- rbinom(3L * nsub_b, 1L, 0.7)
cp_sb <- seq(0, max(tm_sb), length.out = 16L)
t7_2_cur <- system.time(e7$inla.get.poisson.data.2(subj_b, tm_sb, ev_sb, cp_sb))[["elapsed"]]
t7_2_new <- system.time(e7_new$inla.get.poisson.data.2(subj_b, tm_sb, ev_sb, cp_sb))[["elapsed"]]
cat(sprintf(
  "7c get.poisson.data.2 (4000 subj): cur = %.3f s, new = %.3f s (%.1fx)\n",
  t7_2_cur, t7_2_new, t7_2_cur / t7_2_new
))

## =============================================================================
## Finding 8 --- inla.stack.compress()
## =============================================================================

cat("\n=== FINDING 8: stack.R ===\n")

e8 <- make_repo_env(c("stack.R", "sm.R"))
e8_new <- make_repo_env(c("stack.R", "sm.R"))
e8_new$e <- e8
sys.source("audit/proposed/stack-spde/new_stack.R", envir = e8_new)

## 8a. CRITICAL TEST: NA vs NaN in original vs proposed inla.stack.compress!
st_nan <- e8$inla.stack(
  data = list(y = 1:3),
  A = list(Diagonal(3)),
  effects = list(data.frame(x = c(NA_real_, NaN, 1.0), z = c(1, 1, 1))),
  compress = FALSE
)
st_nan_cur <- e8$inla.stack.compress(st_nan)
st_nan_new <- e8_new$inla.stack.compress(st_nan)
cat(sprintf(
  "8a NA vs NaN: input nrow=3, cur nrow=%d (x=%s), new nrow=%d (x=%s)\n",
  st_nan_cur$effects$nrow, paste(st_nan_cur$effects$data$x, collapse = ","),
  st_nan_new$effects$nrow, paste(st_nan_new$effects$data$x, collapse = ",")
))
cat("8a cur A:\n"); print(as.matrix(st_nan_cur$A))
cat("8a new A:\n"); print(as.matrix(st_nan_new$A))

## Also test order(NA, NaN) vs duplicated.data.frame(NA, NaN) directly!
df_nn <- data.frame(x = c(NA_real_, 1.0, NaN, NA_real_, NaN), z = c(1, 1, 1, 1, 1))
st_nn2 <- e8$inla.stack(
  data = list(y = 1:5),
  A = list(Diagonal(5)),
  effects = list(df_nn),
  compress = FALSE
)
st_nn2_cur <- e8$inla.stack.compress(st_nn2)
st_nn2_new <- e8_new$inla.stack.compress(st_nn2)
cat(sprintf(
  "8a NA/1/NaN/NA/NaN: cur nrow=%d, new nrow=%d; cur A colSums=%s, new A colSums=%s\n",
  st_nn2_cur$effects$nrow, st_nn2_new$effects$nrow,
  paste(colSums(st_nn2_cur$A), collapse = ","),
  paste(colSums(st_nn2_new$A), collapse = ",")
))
cat("8a duplicated.data.frame(NA, NaN): ", paste(duplicated(data.frame(x = c(NA_real_, NaN))), collapse = ","), "\n")
cat("8a match(c(NA, NaN), c(NA, NaN)):  ", paste(match(c(NA_real_, NaN), c(NA_real_, NaN)), collapse = ","), "\n")

## 8b. Check Date / POSIXct / factor / character / duplicate rows
n8 <- 50000L
st8 <- e8$inla.stack(
  data = list(y = rnorm(n8)),
  A = list(sparseMatrix(i = seq_len(n8), j = sample(1:5000, n8, replace = TRUE), x = 1, dims = c(n8, 5000)), 1),
  effects = list(
    list(sp = 1:5000),
    data.frame(x1 = sample(1:100, n8, replace = TRUE), f = factor(sample(letters[1:5], n8, replace = TRUE)))
  ),
  compress = FALSE
)
t8_cur <- system.time(c8_cur <- e8$inla.stack.compress(st8))[["elapsed"]]
t8_new <- system.time(c8_new <- e8_new$inla.stack.compress(st8))[["elapsed"]]
cat(sprintf(
  "8b compress (50k obs + 5k spde): cur = %.3f s, new = %.3f s (%.1fx), identical? %s\n",
  t8_cur, t8_new, t8_cur / t8_new, identical(c8_cur, c8_new)
))

## 8c. Check custom S3 / Date / POSIXct where values differ slightly
dt1 <- as.POSIXct("2026-01-01 00:00:00", tz = "UTC") + c(0, 0.1, 0.2, 0)
st_dt <- e8$inla.stack(
  data = list(y = 1:4),
  A = list(Diagonal(4)),
  effects = list(data.frame(t = dt1)),
  compress = FALSE
)
cat("8c POSIXct fractional seconds identical? ",
    identical(e8$inla.stack.compress(st_dt), e8_new$inla.stack.compress(st_dt)), "\n")
cat("   cur nrow =", e8$inla.stack.compress(st_dt)$effects$nrow,
    "new nrow =", e8_new$inla.stack.compress(st_dt)$effects$nrow, "\n")

## =============================================================================
## Finding 9 --- inla.make.lincombs()
## =============================================================================

cat("\n=== FINDING 9: lincomb.R ===\n")

e9 <- make_repo_env(c("lincomb.R", "sm.R"))
e9_new <- make_repo_env(c("lincomb.R", "sm.R"))
sys.source("audit/proposed/posterior-sampling/lincomb_new.R", envir = e9_new)

## Test shapes: empty rows, 1-row, mixed sparse + dense + vector, explicit zeros, NA in dense
A9_s <- sparseMatrix(i = c(1L, 1L, 3L, 3L), j = c(2L, 5L, 1L, 4L), x = c(1, -2, 3, 4), dims = c(4L, 5L))
M9_d <- matrix(c(1, 0, NA, 2, 0, 3, 4, 0), nrow = 4L, ncol = 2L)
v9 <- c(1, NA, 2, 3)

lc9_cur <- e9$inla.make.lincombs(sp = A9_s, dm = M9_d, v = v9)
lc9_new <- e9_new$inla.make.lincombs(sp = A9_s, dm = M9_d, v = v9)
cat("9a mixed + empty row + NA identical? ", identical(lc9_cur, lc9_new), "\n")

## Test 1-row matrix and list(...) expansion
lc9_1_cur <- e9$inla.make.lincombs(sp = A9_s[1, , drop = FALSE], v = 2)
lc9_1_new <- e9_new$inla.make.lincombs(sp = A9_s[1, , drop = FALSE], v = 2)
cat("9a 1-row identical? ", identical(lc9_1_cur, lc9_1_new), "\n")

lc9_list_cur <- e9$inla.make.lincombs(list(sp = A9_s, v = v9))
lc9_list_new <- e9_new$inla.make.lincombs(list(sp = A9_s, v = v9))
cat("9a list(...) identical? ", identical(lc9_list_cur, lc9_list_new), "\n")

## Benchmark + Better fix (t(dgCMatrix) directly, no Tsparse + order!)
nr9 <- 8000L
A9_big <- sparseMatrix(
  i = rep(seq_len(nr9), each = 4L),
  j = sample(1:5000, 4L * nr9, replace = TRUE),
  x = rnorm(4L * nr9),
  dims = c(nr9, 5000L)
)
v9_big <- rnorm(nr9)

t9_cur <- system.time(r9_cur <- e9$inla.make.lincombs(sp = A9_big, v = v9_big))[["elapsed"]]
t9_new <- system.time(r9_new <- e9_new$inla.make.lincombs(sp = A9_big, v = v9_big))[["elapsed"]]

## Test CSC transpose better fix
make_lc_csc <- function(sp, v) {
  At <- t(as(as(as(sp, "dMatrix"), "generalMatrix"), "CsparseMatrix"))
  p <- At@p
  jj <- At@i + 1
  xx <- At@x
  n <- nrow(sp)
  v[is.na(v)] <- 0
  lc <- lapply(seq_len(n), function(idx) {
    s <- p[idx] + 1L
    e <- p[idx + 1L]
    if (s <= e) {
      ii <- s:e
      a1 <- list(sp = list(idx = jj[ii], weight = xx[ii]))
    } else {
      a1 <- list(sp = list(idx = numeric(0), weight = numeric(0)))
    }
    list(a1, list(v = list(weight = v[idx])))
  })
  names(lc) <- paste0("lc", INLA:::inla.num(1:n))
  lc
}
t9_bet <- system.time(r9_bet <- make_lc_csc(A9_big, v9_big))[["elapsed"]]
stopifnot(identical(r9_cur, r9_new), identical(r9_cur, r9_bet))
cat(sprintf(
  "9b 8000 rows: cur = %.3f s, proposed = %.3f s (%.1fx), CSC-transpose = %.3f s (%.1fx)\n",
  t9_cur, t9_new, t9_cur / t9_new, t9_bet, t9_cur / t9_bet
))

## =============================================================================
## Finding 10 --- Marginal toolbox
## =============================================================================

cat("\n=== FINDING 10: marginal.R ===\n")

e10 <- make_repo_env(c("marginal.R", "utils.R"))
e10_new <- make_repo_env(c("marginal.R", "utils.R"))
sys.source("audit/proposed/posterior-sampling/marginal_new.R", envir = e10_new)

## Check installed Deriv / numDeriv
cat("Deriv installed?", requireNamespace("Deriv", quietly = TRUE),
    "| numDeriv installed?", requireNamespace("numDeriv", quietly = TRUE), "\n")

## Test numDeriv::grad on vector output!
if (requireNamespace("numDeriv", quietly = TRUE)) {
  nd_res <- tryCatch(numDeriv::grad(function(x) exp(x), c(0, 1, 2)), error = function(e) e$message)
  cat("10a numDeriv::grad(exp, 0:2) -> ", if (is.character(nd_res)) nd_res else paste(round(nd_res, 6), collapse = ","), "\n")
  ## Test non-trivial function that Deriv cannot differentiate (e.g. pnorm or custom)
  f_nd <- function(x) { y <- numeric(length(x)); for (i in seq_along(x)) y[i] <- exp(x[i]); y }
  nd_vec <- tryCatch(numDeriv::grad(f_nd, seq(-1, 1, length.out = 50)), error = function(e) e$message)
  cat("10a numDeriv::grad(loop-exp, len=50) -> ",
      if (is.character(nd_vec)) nd_vec else paste("len =", length(nd_vec), "max err =", max(abs(nd_vec - exp(seq(-1, 1, length.out = 50))))), "\n")
}

## Test Deriv closure-redefinition bug in proposed marginal_new.R!
m10 <- cbind(x = seq(-4, 4, length.out = 61L), y = dnorm(seq(-4, 4, length.out = 61L)))
helper_scale <- function(z) 2 * z
f_closure <- function(x) helper_scale(x)
tm_c1 <- e10_new$inla.tmarginal(f_closure, m10)
helper_scale <- function(z) 10 * z
tm_c2_cur <- e10$inla.tmarginal(f_closure, m10)
tm_c2_new <- e10_new$inla.tmarginal(f_closure, m10)
cat(sprintf(
  "10b Deriv cache bug in marginal_new.R: max diff after helper redefined = %.3e (0 means no bug)\n",
  max(abs(tm_c2_cur[, "y"] - tm_c2_new[, "y"]))
))

## Test equivalence on exp, decreasing (-x), list vs matrix, mmarginal, zmarginal, dmarginal
stopifnot(identical(e10$inla.tmarginal(exp, m10), e10_new$inla.tmarginal(exp, m10)))
stopifnot(identical(e10$inla.tmarginal(function(x) -x, m10), e10_new$inla.tmarginal(function(x) -x, m10)))
stopifnot(identical(e10$inla.tmarginal(exp, list(x = m10[, 1], y = m10[, 2])),
                    e10_new$inla.tmarginal(exp, list(x = m10[, 1], y = m10[, 2]))))
stopifnot(identical(e10$inla.mmarginal(m10), e10_new$inla.mmarginal(m10)))
stopifnot(identical(e10$inla.zmarginal(m10, silent = TRUE), e10_new$inla.zmarginal(m10, silent = TRUE)))
cat("10c standard marginal functions identical: PASS\n")

## Test edge case: dmarginal with empty x and NA x
cat("10d dmarginal(numeric(0)): cur =",
    tryCatch({ e10$inla.dmarginal(numeric(0), m10); "OK" }, error = function(e) e$message),
    "| new =",
    tryCatch({ length(e10_new$inla.dmarginal(numeric(0), m10)) }, error = function(e) e$message), "\n")

## Benchmark 200 marginals for tmarginal(exp) and mmarginal
t10_tm_cur <- system.time(for (i in 1:200) e10$inla.tmarginal(exp, m10))[["elapsed"]]
t10_tm_new <- system.time(for (i in 1:200) e10_new$inla.tmarginal(exp, m10))[["elapsed"]]
t10_mm_cur <- system.time(for (i in 1:200) e10$inla.mmarginal(m10))[["elapsed"]]
t10_mm_new <- system.time(for (i in 1:200) e10_new$inla.mmarginal(m10))[["elapsed"]]
cat(sprintf(
  "10e 200x tmarginal(exp): cur = %.3f s, new = %.3f s (%.1fx)\n",
  t10_tm_cur, t10_tm_new, t10_tm_cur / t10_tm_new
))
cat(sprintf(
  "10e 200x mmarginal:      cur = %.3f s, new = %.3f s (%.1fx)\n",
  t10_mm_cur, t10_mm_new, t10_mm_cur / t10_mm_new
))

cat("\nDone checking Findings 6-10.\n")
