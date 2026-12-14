################################################################################
#
# Verification of Top 10 findings 1 to 5 from audit/README.md.
#
# Checks diagnosis, edge-case equivalence of proposed fixes, and benchmark claims
# for Findings 1 (options/os cache), 2 (posterior.sample), 3 (lincomb section),
# 4 (scale.model), and 5 (graph utilities).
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

## Helper to load repository R files into a clean env over INLA namespace
make_repo_env <- function(files) {
  e <- new.env(parent = asNamespace("INLA"))
  for (f in files) {
    sys.source(file.path("rinla/R", f), envir = e)
  }
  e
}

## =============================================================================
## Finding 1 --- Cache core-count and OS probes
## =============================================================================

cat("\n=== FINDING 1: options.R & os.R ===\n")

e1 <- make_repo_env(c("options.R", "os.R", "inla.R"))

## Compare detectCores(all.tests = TRUE, logical = FALSE) vs detectCores()
dc_phys <- parallel::detectCores(all.tests = TRUE, logical = FALSE)
dc_log <- parallel::detectCores()
cat(sprintf(
  "detectCores(physical) = %s, detectCores(default/logical) = %s\n",
  dc_phys, dc_log
))

## Benchmark current vs patched inla.getOption.default and inla.os
t_opt_cur <- median(microbenchmark(e1$inla.getOption.default(), times = 20L)$time) / 1e6
t_os_mac <- median(microbenchmark(e1$inla.os("mac"), times = 20L)$time) / 1e6
t_os_lin <- median(microbenchmark(e1$inla.os("linux"), times = 20L)$time) / 1e6
t_os_type <- median(microbenchmark(e1$inla.os.type(), times = 20L)$time) / 1e6

e1p <- make_repo_env(c("options.R", "os.R"))
sys.source("audit/proposed/core-preprocess/patches.R", envir = e1p)
e1p$apply_patches(e1p, which = c("P1", "P2"))

## Warm cache
invisible(e1p$inla.getOption.default())
invisible(e1p$inla.os("mac"))
invisible(e1p$inla.os("linux"))
invisible(e1p$inla.os.type())

t_opt_new <- median(microbenchmark(e1p$inla.getOption.default(), times = 50L)$time) / 1e6
t_os_new <- median(microbenchmark(e1p$inla.os("mac"), times = 50L)$time) / 1e6

cat(sprintf(
  "inla.getOption.default: cur = %.3f ms, new = %.4f ms (%.0fx)\n",
  t_opt_cur, t_opt_new, t_opt_cur / t_opt_new
))
cat(sprintf(
  "inla.os('mac'): cur = %.3f ms, new = %.4f ms; os('linux') cur = %.3f ms; os.type() cur = %.3f ms\n",
  t_os_mac, t_os_new, t_os_lin, t_os_type
))

## Check identical outputs across all OS types
for (tp in c("linux", "mac", "mac.arm64", "windows", "else")) {
  stopifnot(identical(e1$inla.os(tp), e1p$inla.os(tp)))
}
stopifnot(identical(e1$inla.getOption.default(), e1p$inla.getOption.default()))
cat("Finding 1 output equivalence: PASS\n")

## Count system() calls during a small inla() call
sys_count <- 0L
sys_cmds <- character()
trace(
  base::system,
  tracer = quote({
    sys_count <<- sys_count + 1L
    sys_cmds <<- c(sys_cmds, substr(command, 1L, 60L))
  }),
  print = FALSE
)
d_small <- data.frame(y = rnorm(200), x = rnorm(200))
t_small_cur <- system.time(
  fit_small <- inla(y ~ x, data = d_small)
)[["elapsed"]]
untrace(base::system)
cat(sprintf(
  "Small inla() (installed pkg): elapsed = %.3f s, system() calls = %d\n",
  t_small_cur, sys_count
))
print(table(sub(" .*", "", sys_cmds)))

## Check inla.parse.num.threads(":2") difference if clamped physical were reused
cat(sprintf(
  "inla.parse.num.threads(':2') currently returns: %s\n",
  e1$inla.parse.num.threads(":2")
))

## =============================================================================
## Finding 2 --- inla.posterior.sample() per-config binary launch
## =============================================================================

cat("\n=== FINDING 2: posterior.sample.R & qsample.R ===\n")

## Measure binary start-up (inla -V) and tiny qsample
bin_path <- INLA:::inla.call.no.remote()
t_bin <- median(microbenchmark(
  system(paste(shQuote(bin_path), "-V"), intern = TRUE),
  times = 10L
)$time) / 1e6
Q_tiny <- Diagonal(10, 2)
t_qs <- median(microbenchmark(
  INLA::inla.qsample(1L, Q_tiny, num.threads = "1:1"),
  times = 5L
)$time) / 1e6
cat(sprintf("Binary start-up (inla -V): %.1f ms; tiny inla.qsample: %.1f ms\n", t_bin, t_qs))

## Fit a small model with 3 hyperparameters (15 CCD configs) and time sampling
n_f2 <- 500L
d_f2 <- data.frame(
  y = rnorm(n_f2),
  g1 = sample(1:20, n_f2, replace = TRUE),
  g2 = sample(1:20, n_f2, replace = TRUE)
)
fit_f2 <- inla(
  y ~ f(g1, model = "iid") + f(g2, model = "iid"),
  data = d_f2,
  control.compute = list(config = TRUE)
)
n_cfg <- fit_f2$misc$configs$nconfig
t_ps_par <- system.time(
  s_par <- inla.posterior.sample(100L, fit_f2, parallel.configs = TRUE)
)[["elapsed"]]
t_ps_ser <- system.time(
  s_ser <- inla.posterior.sample(100L, fit_f2, parallel.configs = FALSE)
)[["elapsed"]]
cat(sprintf(
  "inla.posterior.sample(100) on %d configs: parallel = %.3f s, serial = %.3f s\n",
  n_cfg, t_ps_par, t_ps_ser
))

## Check upper-triangle Q in configs (relates to Bug 1 and Matrix prototype)
Q1 <- fit_f2$misc$configs$config[[1]]$Q
Q1_t <- as(Q1, "TsparseMatrix")
cat(sprintf(
  "Config 1 Q class: %s, isSymmetric: %s, nnz lower = %d, nnz upper = %d\n",
  class(Q1)[1], isSymmetric(Q1), sum(Q1_t@i > Q1_t@j), sum(Q1_t@i < Q1_t@j)
))

## =============================================================================
## Finding 3 --- inla.lincomb.section()
## =============================================================================

cat("\n=== FINDING 3: sections.R inla.lincomb.section() ===\n")

e3 <- make_repo_env(c("sections.R", "lincomb.R", "sm.R", "utils.R"))
e3_ps <- make_repo_env(c("sections.R", "lincomb.R", "sm.R", "utils.R"))
sys.source("audit/proposed/posterior-sampling/lincomb_section_new.R", envir = e3_ps)

## Build bench_lincomb_v3 version in a separate env
e3_v3 <- make_repo_env(c("sections.R", "lincomb.R", "sm.R", "utils.R"))
e3_v3$inla.lincomb.section <- function(file, data.dir, contr, lincomb) {
  if (!is.null(lincomb)) {
    fnm <- inla.tempfile(tmpdir = data.dir)
    file.create(fnm)
    fp.binary <- file(fnm, "wb")
    on.exit(close(fp.binary))
    nlc <- length(lincomb)
    numlen <- inla.numlen(nlc)
    nams <- names(lincomb)
    if (is.null(nams)) nams <- rep(NA_character_, nlc)
    use.num <- is.na(nams) | nams == ""
    secnames <- character(nlc)
    secnames[use.num] <- paste("lincomb.", inla.num(which(use.num), width = numlen), sep = "")
    secnames[!use.num] <- paste("lincomb.", nams[!use.num], sep = "")
    dup <- which(duplicated(secnames))
    if (length(dup) > 0L) {
      stop(paste("Duplicated name [", secnames[dup[1L]], "] in 'lincomb'; need unique names or NA or ''.", sep = ""))
    }
    offsets <- integer(nlc)
    for (i in seq_len(nlc)) {
      lc <- lincomb[[i]]
      offsets[i] <- as.integer(seek(fp.binary, where = NA))
      writeBin(as.integer(length(lc)), fp.binary)
      for (j in seq_along(lc)) {
        lc.j.name <- as.character(names(lc[[j]]))
        lc.j <- lc[[j]][[1]]
        if (is.null(lc.j$idx) && length(lc.j$weight) == 1) lc.j$idx <- 1
        idx <- lc.j$idx[!is.na(lc.j$idx)]
        weight <- lc.j$weight[!is.na(lc.j$weight)]
        if (length(idx) == 0 || length(weight) == 0) {
          stop(paste("lincomb", secnames[i], "has only zero entries. This is not allowed"))
        }
        stopifnot(length(idx) == length(weight))
        writeBin(as.integer(nchar(lc.j.name)), fp.binary)
        writeBin(as.character(lc.j.name), fp.binary)
        writeBin(as.integer(length(idx)), fp.binary)
        writeBin(as.integer(idx), fp.binary)
        writeBin(as.double(weight), fp.binary)
      }
    }
    fnm.new <- gsub(data.dir, "$inladatadir", fnm, fixed = TRUE)
    verbose <- if (is.null(contr$verbose)) NULL else if (contr$verbose) "verbose  = 1\n" else "verbose  = 0\n"
    txt <- paste0(
      "\n", "!", gsub("[$]", "|S|", inla.trim(secnames)), "!", "\n",
      "type = lincomb\n",
      "lincomb.order =  ", seq_len(nlc), " \n",
      if (is.null(verbose)) "" else verbose,
      "file.offset = ", offsets, "\n",
      "filename =  ", fnm.new, " \n",
      "\n"
    )
    cat(txt, sep = "", file = file, append = TRUE)
  }
}
environment(e3_v3$inla.lincomb.section) <- e3_v3

run_lc_sec <- function(env, lc, contr = list(verbose = FALSE)) {
  dd <- tempfile("lc_", tmpdir = tmp_dir)
  dir.create(dd)
  f_ini <- file.path(dd, "Model.ini")
  file.create(f_ini)
  t0 <- proc.time()[["elapsed"]]
  env$inla.lincomb.section(f_ini, dd, contr, lc)
  el <- proc.time()[["elapsed"]] - t0
  ini <- readLines(f_ini, warn = FALSE)
  bin_files <- setdiff(list.files(dd, full.names = TRUE), f_ini)
  bin <- if (length(bin_files) == 1L) readBin(bin_files, raw(), file.info(bin_files)$size) else raw(0)
  unlink(dd, recursive = TRUE)
  list(elapsed = el, ini = ini, bin = bin)
}

## Test byte-for-byte ini equivalence!
lc_small <- e3$inla.make.lincombs(x = rnorm(5), idx = sparseMatrix(i = 1:5, j = 1:5, x = 1))
names(lc_small) <- c("a$b", " c ", NA, "", "d")
r_cur <- run_lc_sec(e3, lc_small)
r_ps <- run_lc_sec(e3_ps, lc_small)
r_v3 <- run_lc_sec(e3_v3, lc_small)

## Mask random filename line for comparison
mask_fn <- function(x) sub("filename = .*", "filename = <MASK>", x)
cat("lincomb_section_new byte-identical ini? ", identical(mask_fn(r_cur$ini), mask_fn(r_ps$ini)), "\n")
cat("bench_lincomb_v3 byte-identical ini?    ", identical(mask_fn(r_cur$ini), mask_fn(r_v3$ini)), "\n")
cat("bin identical (ps / v3)?                ", identical(r_cur$bin, r_ps$bin), identical(r_cur$bin, r_v3$bin), "\n")
if (!identical(mask_fn(r_cur$ini), mask_fn(r_v3$ini))) {
  diffs <- which(mask_fn(r_cur$ini) != mask_fn(r_v3$ini))
  cat("First ini diffs:\n")
  for (d in head(diffs, 4L)) {
    cat(sprintf("  line %d cur: %s\n", d, shQuote(r_cur$ini[d])))
    cat(sprintf("  line %d  v3: %s\n", d, shQuote(r_v3$ini[d])))
  }
}

## Test empty list() edge case!
r_emp_cur <- run_lc_sec(e3, list())
r_emp_v3 <- run_lc_sec(e3_v3, list())
cat(sprintf(
  "Empty list(): cur lines = %d, v3 lines = %d\n",
  length(r_emp_cur$ini), length(r_emp_v3$ini)
))

## Test contr$verbose = NA and numeric
r_vnum_cur <- run_lc_sec(e3, lc_small[1], contr = list(verbose = 1))
r_vnum_v3 <- run_lc_sec(e3_v3, lc_small[1], contr = list(verbose = 1))
cat("verbose = 1 match? ", identical(mask_fn(r_vnum_cur$ini), mask_fn(r_vnum_v3$ini)), "\n")

## Benchmark at 2000 lincombs
A_lc <- sparseMatrix(i = rep(1:2000, each = 3), j = sample(1:5000, 6000, replace = TRUE), x = rnorm(6000), dims = c(2000, 5000))
lc_2k <- e3$inla.make.lincombs(x = rnorm(2000), sp = A_lc)
b3_cur <- run_lc_sec(e3, lc_2k)$elapsed
b3_ps <- run_lc_sec(e3_ps, lc_2k)$elapsed
b3_v3 <- run_lc_sec(e3_v3, lc_2k)$elapsed
cat(sprintf(
  "2000 lincombs: cur = %.3f s, ps = %.3f s (%.1fx), v3 = %.3f s (%.1fx)\n",
  b3_cur, b3_ps, b3_cur / b3_ps, b3_v3, b3_cur / b3_v3
))

## =============================================================================
## Finding 4 --- inla.scale.model.internal()
## =============================================================================

cat("\n=== FINDING 4: scale.model.R ===\n")

e4 <- make_repo_env(c("scale.model.R", "read.graph.R", "sm.R"))
e4_new <- make_repo_env(c("scale.model.R", "read.graph.R", "sm.R"))
sys.source("audit/proposed/graph-q-utils/new_scale_model.R", envir = e4_new)

## Helper to make a graph Laplacian Q with K islands + optional singletons
make_island_Q <- function(comp_sizes) {
  blocks <- lapply(comp_sizes, function(m) {
    if (m == 1L) {
      sparseMatrix(i = 1L, j = 1L, x = 0, dims = c(1L, 1L))
    } else {
      ## Chain graph
      i <- seq_len(m - 1L)
      A <- sparseMatrix(i = c(i, i + 1L), j = c(i + 1L, i), x = -1, dims = c(m, m))
      diag(A) <- -rowSums(A)
      A
    }
  })
  bdiag(blocks)
}

## Edge cases:
## 4a. Multi-component with singleton and global constraint
Q_4a <- make_island_Q(c(5L, 4L, 1L, 3L, 1L))
constr_4a <- list(A = matrix(1, 1, nrow(Q_4a)), e = 0)
res4_cur <- e4$inla.scale.model.internal(Q_4a, constr = constr_4a)
res4_new <- e4_new$inla.scale.model.internal(Q_4a, constr = constr_4a)
cat(sprintf(
  "4a classes: cur = %s, new = %s\n",
  class(res4_cur$Q)[1], class(res4_new$Q)[1]
))
cat(sprintf(
  "4a max abs diff Q: %.3e, var: %.3e\n",
  max(abs(as.matrix(res4_cur$Q) - as.matrix(res4_new$Q))),
  max(abs(res4_cur$var - res4_new$var))
))

## 4b. Non-singular Q (constr = NULL) with islands + dimnames
Q_4b <- make_island_Q(c(6L, 4L, 1L)) + Diagonal(11L, 1)
dimnames(Q_4b) <- list(paste0("r", 1:11), paste0("c", 1:11))
r4b_cur <- e4$inla.scale.model.internal(Q_4b, constr = NULL)
r4b_new <- e4_new$inla.scale.model.internal(Q_4b, constr = NULL)
cat(sprintf(
  "4b dimnames cur = %s, new = %s; max diff Q = %.3e\n",
  !is.null(dimnames(r4b_cur$Q)), !is.null(dimnames(r4b_new$Q)),
  max(abs(as.matrix(r4b_cur$Q) - as.matrix(r4b_new$Q)))
))

## 4c. Partial constraint (only touches component 1, NOT component 2!)
Q_4c <- make_island_Q(c(5L, 4L)) + Diagonal(9L, 0.5)
constr_4c <- list(A = matrix(c(rep(1, 5), rep(0, 4)), 1, 9), e = 0)
r4c_cur <- e4$inla.scale.model.internal(Q_4c, constr = constr_4c)
r4c_new <- e4_new$inla.scale.model.internal(Q_4c, constr = constr_4c)
cat(sprintf(
  "4c partial constr max diff Q = %.3e, var = %.3e\n",
  max(abs(as.matrix(r4c_cur$Q) - as.matrix(r4c_new$Q))),
  max(abs(r4c_cur$var - r4c_new$var))
))

## 4d. Zero constraint rows for ALL components in a batch!
Q_4d <- make_island_Q(c(5L, 4L)) + Diagonal(9L, 0.5)
constr_4d <- list(A = matrix(0, 1, 9), e = 0)
r4d_cur <- tryCatch(e4$inla.scale.model.internal(Q_4d, constr = constr_4d), error = function(e) e$message)
r4d_new <- tryCatch(e4_new$inla.scale.model.internal(Q_4d, constr = constr_4d), error = function(e) e$message)
cat("4d all-zero constr: cur ok? ", is.list(r4d_cur), " new ok? ", is.list(r4d_new), "\n")
if (is.list(r4d_cur) && is.list(r4d_new)) {
  cat("4d max diff Q:", max(abs(as.matrix(r4d_cur$Q) - as.matrix(r4d_new$Q))), "\n")
} else {
  cat("4d cur:", if (is.character(r4d_cur)) r4d_cur else "OK", " new:", if (is.character(r4d_new)) r4d_new else "OK", "\n")
}

## 4e. Single 1x1 matrix
Q_4e <- matrix(5, 1, 1)
r4e_cur <- e4$inla.scale.model.internal(Q_4e)
r4e_new <- e4_new$inla.scale.model.internal(Q_4e)
cat(sprintf(
  "4e 1x1: cur class = %s, new class = %s, equal values = %s\n",
  class(r4e_cur$Q)[1], class(r4e_new$Q)[1],
  identical(as.matrix(r4e_cur$Q), as.matrix(r4e_new$Q))
))

## 4f. Benchmark: 10 islands of size 100 each + 1 large component of 20000
Q_isl <- make_island_Q(rep(100L, 15L))
c_isl <- list(A = matrix(1, 1, nrow(Q_isl)), e = 0)
t4_isl_cur <- system.time(r_isl_cur <- e4$inla.scale.model.internal(Q_isl, constr = c_isl))[["elapsed"]]
t4_isl_new <- system.time(r_isl_new <- e4_new$inla.scale.model.internal(Q_isl, constr = c_isl))[["elapsed"]]
cat(sprintf(
  "15 islands (1500 nodes): cur = %.3f s, new = %.3f s (%.1fx), max rel diff = %.3e\n",
  t4_isl_cur, t4_isl_new, t4_isl_cur / t4_isl_new,
  max(abs(r_isl_cur$var - r_isl_new$var) / r_isl_cur$var)
))

Q_big <- make_island_Q(30000L)
c_big <- list(A = matrix(1, 1, nrow(Q_big)), e = 0)
t4_big_cur <- system.time(r_big_cur <- e4$inla.scale.model.internal(Q_big, constr = c_big))[["elapsed"]]
t4_big_new <- system.time(r_big_new <- e4_new$inla.scale.model.internal(Q_big, constr = c_big))[["elapsed"]]
cat(sprintf(
  "Single component (30000 nodes): cur = %.3f s, new = %.3f s (%.1fx), max rel diff = %.3e\n",
  t4_big_cur, t4_big_new, t4_big_cur / t4_big_new,
  max(abs(r_big_cur$var - r_big_new$var) / r_big_cur$var)
))

## =============================================================================
## Finding 5 --- Graph handling
## =============================================================================

cat("\n=== FINDING 5: read.graph.R & graph.matrix.R ===\n")

e5 <- make_repo_env(c("read.graph.R", "graph.matrix.R", "sm.R"))
e5_new <- make_repo_env(c("read.graph.R", "graph.matrix.R", "sm.R"))
sys.source("audit/proposed/graph-q-utils/new_graph.R", envir = e5_new)

## 5a. Matrix with isolated nodes at start, middle (consecutive), and end
Q_g1 <- make_island_Q(c(1L, 3L, 1L, 1L, 2L, 1L))
g1_cur <- e5$inla.read.graph(Q_g1)
g1_new <- e5_new$inla.read.graph(Q_g1)
cat("5a cc identical? ", identical(g1_cur$cc, g1_new$cc), "\n")
cat("5a nnbs identical? ", identical(g1_cur$nnbs, g1_new$nnbs), "\n")
cat("5a nbs cur types: ", paste(vapply(g1_cur$nbs, typeof, ""), collapse = ","), "\n")
cat("5a nbs new types: ", paste(vapply(g1_new$nbs, typeof, ""), collapse = ","), "\n")

## 5b. Matrix with explicit off-diagonal structural zero
Q_g2 <- as(matrix(c(1, 0, 0, 0, 1, 1, 0, 1, 1), 3, 3), "dgTMatrix")
## Inject an explicit zero at (1, 2)
Q_g2@i <- c(Q_g2@i, 0L, 1L)
Q_g2@j <- c(Q_g2@j, 1L, 0L)
Q_g2@x <- c(Q_g2@x, 0, 0)
g2_cur <- e5$inla.read.graph(Q_g2)
g2_new <- e5_new$inla.read.graph(Q_g2)
cat("5b explicit zero nbs[[1]] cur:", typeof(g2_cur$nbs[[1]]), length(g2_cur$nbs[[1]]),
    "new:", typeof(g2_new$nbs[[1]]), length(g2_new$nbs[[1]]), "\n")

## 5c. Matrix with NA entry!
Q_na <- matrix(c(1, NA, 0, NA, 1, 1, 0, 1, 1), 3, 3)
g_na_cur <- e5$inla.read.graph(Q_na)
g_na_new <- e5_new$inla.read.graph(Q_na)
cat("5c NA matrix nbs[[1]] cur:", paste(g_na_cur$nbs[[1]], collapse = ","),
    "new:", paste(g_na_new$nbs[[1]], collapse = ","), "\n")
cat("5c NA matrix cc$id cur:", paste(g_na_cur$cc$id, collapse = ","),
    "new:", paste(g_na_new$cc$id, collapse = ","), "\n")

## 5d. ASCII and binary write byte-for-byte comparison with isolated nodes!
f_asc_cur <- file.path(tmp_dir, "g_cur.asc")
f_asc_new <- file.path(tmp_dir, "g_new.asc")
f_bin_cur <- file.path(tmp_dir, "g_cur.bin")
f_bin_new <- file.path(tmp_dir, "g_new.bin")
e5$inla.write.graph(g1_new, filename = f_asc_cur, mode = "ascii")
e5_new$inla.write.graph(g1_new, filename = f_asc_new, mode = "ascii")
e5$inla.write.graph(g1_new, filename = f_bin_cur, mode = "binary")
e5_new$inla.write.graph(g1_new, filename = f_bin_new, mode = "binary")

raw_asc_cur <- readBin(f_asc_cur, raw(), file.info(f_asc_cur)$size)
raw_asc_new <- readBin(f_asc_new, raw(), file.info(f_asc_new)$size)
raw_bin_cur <- readBin(f_bin_cur, raw(), file.info(f_bin_cur)$size)
raw_bin_new <- readBin(f_bin_new, raw(), file.info(f_bin_new)$size)
cat("5d binary write byte-identical? ", identical(raw_bin_cur, raw_bin_new), "\n")
cat("5d ascii write byte-identical?  ", identical(raw_asc_cur, raw_asc_new), "\n")
if (!identical(raw_asc_cur, raw_asc_new)) {
  cat("  asc cur lines:\n")
  print(readLines(f_asc_cur))
  cat("  asc new lines:\n")
  print(readLines(f_asc_new))
}

## 5e. Read back binary and ascii
g_rb_cur <- e5$inla.read.graph(f_bin_cur)
g_rb_new <- e5_new$inla.read.graph(f_bin_cur)
g_ra_cur <- e5$inla.read.graph(f_asc_cur)
g_ra_new <- e5_new$inla.read.graph(f_asc_cur)
cat("5e read binary identical? ", identical(g_rb_cur, g_rb_new), "\n")
cat("5e read ascii identical?  ", identical(g_ra_cur, g_ra_new), "\n")

## 5f. inla.graph2matrix identical?
m_cur <- e5$inla.graph2matrix(g1_new)
m_new <- e5_new$inla.graph2matrix(g1_new)
cat("5f graph2matrix identical? ", identical(m_cur, m_new), "\n")

## 5g. Benchmark matrix -> graph at 50000 nodes (with 200 islands + 500 singletons)
Q_gbig <- make_island_Q(c(rep(240L, 200L), rep(1L, 500L), 1500L))
t5_cur <- system.time(gb_cur <- e5$inla.read.graph(Q_gbig))[["elapsed"]]
t5_new <- system.time(gb_new <- e5_new$inla.read.graph(Q_gbig))[["elapsed"]]
cat(sprintf(
  "5g matrix->graph (50k nodes, 701 comps): cur = %.3f s, new = %.3f s (%.1fx)\n",
  t5_cur, t5_new, t5_cur / t5_new
))

cat("\nDone checking Findings 1-5.\n")
