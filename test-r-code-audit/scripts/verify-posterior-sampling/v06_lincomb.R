## Verify make.lincombs (quadratic sparse rows) and lincomb.section (cat
## append per line): identity on edge cases, timings, and share of a real
## inla() call with lincombs.
suppressPackageStartupMessages({library(INLA); library(Matrix)})
inla.setOption(num.threads = "2:1")
aud <- "/private/tmp/claude-501/s/600391098748/scratchpad/audit/posterior-sampling"
repo_r <- "/Users/haziqj/GitHub/r-inla/.claude/worktrees/r-inla-speed-audit-42a1c5/rinla/R"
eo <- new.env(parent = asNamespace("INLA")); sys.source(file.path(repo_r, "lincomb.R"), envir = eo)
sys.source(file.path(repo_r, "sections.R"), envir = eo)
en <- new.env(parent = asNamespace("INLA")); sys.source(file.path(repo_r, "lincomb.R"), envir = en)
sys.source(file.path(repo_r, "sections.R"), envir = en)
sys.source(file.path(aud, "lincomb_new.R"), envir = en); sys.source(file.path(aud, "lincomb_section_new.R"), envir = en)
set.seed(11)
mkA <- function(nr, nc, k, empty = 0) {
  i <- rep(seq_len(nr), each = k); j <- sample(nc, nr * k, replace = TRUE)
  A <- sparseMatrix(i = i, j = j, x = runif(nr * k), dims = c(nr, nc))
  if (empty) A[sample(nr, empty), ] <- 0
  drop0(A)
}
## ----- identity
A1 <- mkA(300, 100, 3, empty = 7)
D <- matrix(rnorm(300 * 6), 300, 6, dimnames = list(NULL, paste0("c", 1:6)))
D[sample(length(D), 200)] <- 0; D[sample(length(D), 50)] <- NA
D1 <- D[, 1, drop = FALSE]; Dn <- unname(D)
v <- rnorm(300); v[3] <- NA
cases <- list(
  quote(inla.make.lincombs("(Intercept)" = rep(1, 300), idx = A1)),
  quote(inla.make.lincombs(idx = A1)),
  quote(inla.make.lincombs(idx = as(A1, "CsparseMatrix"), x = v)),
  quote(inla.make.lincombs("(Intercept)" = rep(1, 300), d = D)),
  quote(inla.make.lincombs(d = D1)), quote(inla.make.lincombs(d = Dn, idx = A1)),
  quote(inla.make.lincombs(x = v)),
  quote(inla.make.lincombs(idx = A1[1, , drop = FALSE])),
  quote(inla.make.lincombs(idx = as.matrix(A1)))
)
for (cl in cases) {
  a <- eval(cl, list(inla.make.lincombs = eo$inla.make.lincombs))
  b <- eval(cl, list(inla.make.lincombs = en$inla.make.lincombs))
  cat(sprintf("%-70s identical=%s\n", substr(deparse(cl), 1, 70), identical(a, b)))
}
## ----- timings make.lincombs
for (nr in c(2000L, 8000L)) {
  A <- mkA(nr, 2000, 3)
  to <- system.time(a <- eo$inla.make.lincombs("(Intercept)" = rep(1, nr), field = A))[["elapsed"]]
  tn <- system.time(b <- en$inla.make.lincombs("(Intercept)" = rep(1, nr), field = A))[["elapsed"]]
  cat(sprintf("make.lincombs sparse %d rows (3 nnz): old %.2f new %.3f ratio %.0fx identical=%s\n", nr, to, tn, to / tn, identical(a, b)))
}
Dd <- matrix(rnorm(4000 * 20), 4000, 20, dimnames = list(NULL, paste0("b", 1:20)))
to <- system.time(a <- eo$inla.make.lincombs(d = Dd))[["elapsed"]]; tn <- system.time(b <- en$inla.make.lincombs(d = Dd))[["elapsed"]]
cat(sprintf("make.lincombs dense 4000x20: old %.2f new %.2f identical=%s\n", to, tn, identical(a, b)))

## ----- section writer: byte identity and timings
wr <- function(e, lc, dd) {
  dir.create(dd, showWarnings = FALSE); ini <- file.path(dd, "Model.ini"); file.create(ini)
  set.seed(5)
  t <- system.time(e$inla.lincomb.section(ini, dd, list(verbose = FALSE), lc))[["elapsed"]]
  bin <- setdiff(list.files(dd, full.names = TRUE), ini)
  txt <- gsub(basename(bin), "BIN", readLines(ini), fixed = TRUE)
  list(t = t, txt = txt, bin = readBin(bin, "raw", file.info(bin)$size))
}
for (nr in c(1000L, 5000L)) {
  lc <- en$inla.make.lincombs("(Intercept)" = rep(1, nr), field = mkA(nr, 2000, 3))
  a <- wr(eo, lc, tempfile("o")); b <- wr(en, lc, tempfile("n"))
  cat(sprintf("lincomb.section %d: old %.2f new %.2f ratio %.1fx txt identical=%s bin identical=%s\n",
              nr, a$t, b$t, a$t / b$t, identical(a$txt, b$txt), identical(a$bin, b$bin)))
}
lc <- en$inla.make.lincombs(x = rnorm(50)); names(lc)[c(3, 9)] <- c("zz", "zz")
eo_err <- try(wr(eo, lc, tempfile("o")), silent = TRUE); en_err <- try(wr(en, lc, tempfile("n")), silent = TRUE)
cat("dup msg same:", identical(conditionMessage(attr(eo_err, "condition")), conditionMessage(attr(en_err, "condition"))), "\n")
lc <- c(inla.make.lincomb(x = 1), inla.make.lincomb(x = 2)); names(lc) <- c(NA, "")
a <- wr(eo, lc, tempfile("o")); b <- wr(en, lc, tempfile("n"))
cat("NA/'' names txt identical:", identical(a$txt, b$txt), "\n")
a <- wr(eo, unname(lc), tempfile("o")); b <- wr(en, unname(lc), tempfile("n"))
cat("unnamed txt identical:", identical(a$txt, b$txt), "\n")

## ----- share of a whole inla() call with 4000 lincombs
nr <- 4000L; ng <- 2000L
g <- sample(ng, 6000, replace = TRUE); y <- rnorm(6000, rnorm(ng)[g])
A <- mkA(nr, ng, 3)
t_mk <- system.time(lcs <- inla.make.lincombs("(Intercept)" = rep(1, nr), g = A))[["elapsed"]]
t_fit <- system.time(r <- inla(y ~ 1 + f(g, model = "iid", values = 1:ng), data = data.frame(y, g), lincomb = lcs))[["elapsed"]]
t_fit0 <- system.time(r0 <- inla(y ~ 1 + f(g, model = "iid", values = 1:ng), data = data.frame(y, g)))[["elapsed"]]
cat(sprintf("installed make.lincombs(4000): %.2f s; inla() with 4000 lincombs: %.2f s; without lincombs: %.2f s; cpu: %s\n",
            t_mk, t_fit, t_fit0, paste(round(r$cpu.used, 2), collapse = " ")))
