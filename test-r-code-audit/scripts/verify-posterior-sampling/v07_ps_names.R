## Verify ps-per-sample-names-copy-and-matvec: identity (incl. a model with a
## pA/A-matrix stack), wall time, retained memory.
suppressPackageStartupMessages({library(INLA); library(Matrix)})
inla.setOption(num.threads = "2:1")
out <- "/private/tmp/claude-501/s/600391098748/scratchpad/audit/verify-posterior-sampling"
aud <- "/private/tmp/claude-501/s/600391098748/scratchpad/audit/posterior-sampling"
repo_r <- "/Users/haziqj/GitHub/r-inla/.claude/worktrees/r-inla-speed-audit-42a1c5/rinla/R"
eo <- new.env(parent = asNamespace("INLA")); sys.source(file.path(repo_r, "posterior.sample.R"), envir = eo)
en <- new.env(parent = asNamespace("INLA")); sys.source(file.path(repo_r, "posterior.sample.R"), envir = en)
sys.source(file.path(aud, "ps_new.R"), envir = en)
eo$inla.create.sn.cache()
memrun <- function(f) { invisible(gc()); g0 <- sum(gc()[, 2]); t <- system.time(v <- f())[["elapsed"]]; invisible(gc()); list(v = v, t = t, mb = sum(gc()[, 2]) - g0) }
## ----- small stack model (pA present?)
set.seed(2)
nloc <- 400; loc <- matrix(runif(2 * nloc), nloc, 2)
grp <- sample(300, nloc, replace = TRUE)
Am <- sparseMatrix(i = 1:nloc, j = grp, x = 1, dims = c(nloc, 300))
y <- rpois(nloc, exp(0.3 + rnorm(300, sd = 0.5)[grp]))
st <- inla.stack(data = list(y = y), A = list(Am, 1), effects = list(g = 1:300, b0 = rep(1, nloc)))
fs <- inla(y ~ 0 + b0 + f(g, model = "iid"), family = "poisson", data = inla.stack.data(st),
           control.predictor = list(A = inla.stack.A(st)), control.compute = list(config = TRUE))
cs <- fs$misc$configs
cat("stack fit: nrow(pA) =", nrow(cs$pA), " nrow(A) =", nrow(cs$A), " length(offsets) =", length(cs$offsets),
    " dimnames(A) null:", is.null(dimnames(cs$A)), "\n")
for (an in c(TRUE, FALSE)) for (sel in list(list(), list(g = 1:5, APredictor = 1:3))) {
  set.seed(1); a <- eo$inla.posterior.sample(50, fs, seed = 9L, add.names = an, selection = sel)
  set.seed(1); b <- en$inla.posterior.sample(50, fs, seed = 9L, add.names = an, selection = sel)
  cat("  stack add.names =", an, " selection =", length(sel) > 0, " identical:", identical(a, b), "\n")
}
set.seed(1); a <- eo$inla.posterior.sample(1, fs, seed = 9L); set.seed(1); b <- en$inla.posterior.sample(1, fs, seed = 9L)
cat("  n = 1 identical:", identical(a, b), "\n")
## ----- big compact fit
fit <- readRDS(file.path(aud, "fit_pois.rds"))
for (rep in 1:2) {
  set.seed(42); a <- memrun(function() eo$inla.posterior.sample(1000, fit, seed = 123L))
  set.seed(42); b <- memrun(function() en$inla.posterior.sample(1000, fit, seed = 123L))
  cat(sprintf("big compact n=1000 seed: old %.2f s %.0f MB | new %.2f s %.0f MB | identical %s\n",
              a$t, a$mb, b$t, b$mb, identical(a$v, b$v)))
  rm(a, b); invisible(gc())
}
set.seed(42); a <- memrun(function() eo$inla.posterior.sample(1000, fit))
set.seed(42); b <- memrun(function() en$inla.posterior.sample(1000, fit))
cat(sprintf("big compact n=1000 default (parallel): old %.2f s %.0f MB | new %.2f s %.0f MB\n", a$t, a$mb, b$t, b$mb))
rm(a, b, fit); invisible(gc())
## ----- classic small fit memory (names shared already?)
fc <- readRDS(file.path(out, "fit_classic_small.rds"))
set.seed(42); a <- memrun(function() eo$inla.posterior.sample(500, fc, seed = 123L, skew.corr = FALSE))
set.seed(42); b <- memrun(function() en$inla.posterior.sample(500, fc, seed = 123L, skew.corr = FALSE))
cat(sprintf("classic n=500 (no skew): old %.2f s %.1f MB | new %.2f s %.1f MB | identical %s\n", a$t, a$mb, b$t, b$mb, identical(a$v, b$v)))
