################################################################################
#
# Additional benchmarks for missed speed-ups (inla.cpo, inla.merge,
# pc-bym.R:106) and ranking contenders (lp.scale, library(INLA) startup).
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

## =============================================================================
## 1 --- inla.cpo() manual refit at n = 20000 with config + predictor marginals
## =============================================================================

cat("\n=== 1. inla.cpo() at n = 20000 ===\n")
n_c <- 20000L
d_c <- data.frame(
  y = rnorm(n_c),
  x = rnorm(n_c),
  g = rep(1:500, each = 40L)
)
fit_c <- inla(
  y ~ x + f(g, model = "iid"),
  data = d_c,
  control.compute = list(cpo = TRUE, config = TRUE, return.marginals.predictor = TRUE),
  control.predictor = list(compute = TRUE)
)
run_cpo_one <- function(result, idx, strip = FALSE) {
  r <- result
  r$.args$control.expert <- list(cpo.manual = TRUE, cpo.idx = idx)
  r$.args$control.mode <- list(
    result = NULL,
    fixed = r$.args$control.mode$fixed,
    theta = r$mode$theta,
    x = r$mode$x,
    restart = TRUE
  )
  r$.args$control.compute$dic <- r$.args$control.compute$waic <- FALSE
  if (strip) {
    r$.args$control.compute$return.marginals <- FALSE
    r$.args$control.compute$return.marginals.predictor <- FALSE
    r$.args$control.compute$config <- FALSE
    r$.args$control.compute$po <- FALSE
    r$.args$control.compute$q <- FALSE
    r$.args$control.compute$graph <- FALSE
    r$.args$control.compute$hyperpar <- FALSE
    r$.args$control.predictor$compute <- FALSE
    r$.args$lincomb <- NULL
    r$.args$quantiles <- numeric(0)
  }
  r$.args$num.threads <- "2:1"
  rr <- inla.rerun(r, plain = TRUE)$cpo
  list(cpo = rr$cpo[idx], pit = rr$pit[idx], failure = rr$failure[idx])
}
t_c_cur <- system.time(r_c1 <- run_cpo_one(fit_c, 1L, strip = FALSE))[["elapsed"]]
t_c_new <- system.time(r_c2 <- run_cpo_one(fit_c, 1L, strip = TRUE))[["elapsed"]]
cat(sprintf(
  "n=20k manual CPO refit: cur = %.3f s, stripped = %.3f s (%.2fx); diff cpo = %.2e, pit = %.2e\n",
  t_c_cur, t_c_new, t_c_cur / t_c_new,
  abs(r_c1$cpo - r_c2$cpo), abs(r_c1$pit - r_c2$pit)
))

## =============================================================================
## 2 --- inla.merge() merge.marginals() across 5 models x 500 random nodes
## =============================================================================

cat("\n=== 2. inla.merge() ===\n")
n_m <- 500L
d_m <- data.frame(y = rnorm(n_m), x = rnorm(n_m), g = seq_len(n_m))
fits <- lapply(c(0, 0.5, 1, 1.5, 2), function(lp) {
  inla(
    y ~ x + f(g, model = "iid"),
    data = d_m,
    control.family = list(hyper = list(prec = list(initial = lp, fixed = TRUE))),
    control.predictor = list(compute = TRUE)
  )
})
t_m_cur <- system.time(
  m_cur <- suppressWarnings(inla.merge(fits, mc.cores = 1L))
)[["elapsed"]]

## Evaluate merge.marginals with vectorised dmarginal (already in Finding 10) vs
## skipping redundant inla.smarginal inside dmarginal (splining raw marginal directly)
e_m <- new.env(parent = asNamespace("INLA"))
sys.source("rinla/R/marginal.R", envir = e_m)
sys.source("audit/proposed/posterior-sampling/marginal_new.R", envir = e_m)
sys.source("rinla/R/merge.R", envir = e_m)
t_m_f10 <- system.time(
  m_f10 <- suppressWarnings(e_m$inla.merge(fits, mc.cores = 1L))
)[["elapsed"]]
cat(sprintf(
  "inla.merge (5 models x 500 nodes, 1 core): cur = %.3f s, with Finding 10 dmarginal = %.3f s (%.1fx)\n",
  t_m_cur, t_m_f10, t_m_cur / t_m_f10
))

## =============================================================================
## 3 --- Ranking contenders: lp.scale default & library(INLA) load time
## =============================================================================

cat("\n=== 3. Ranking contenders ===\n")
e_sd <- new.env(parent = asNamespace("INLA"))
sys.source("rinla/R/set.default.arguments.R", envir = e_sd)
sys.source("rinla/R/hyper.R", envir = e_sd)
sys.source("rinla/R/models.R", envir = e_sd)
t_lps <- median(microbenchmark(e_sd$inla.set.control.lp.scale.default(), times = 10L)$time) / 1e6
cat(sprintf("inla.set.control.lp.scale.default() per inla() call: %.2f ms\n", t_lps))

## Fresh R process timings for library(INLA) vs loadNamespace("fmesher")
t_lib_inla <- as.numeric(system(
  "Rscript -e 'cat(system.time(suppressPackageStartupMessages(library(INLA)))[[\"elapsed\"]])'",
  intern = TRUE
))
t_lib_fm <- as.numeric(system(
  "Rscript -e 'cat(system.time(suppressPackageStartupMessages(loadNamespace(\"fmesher\")))[[\"elapsed\"]])'",
  intern = TRUE
))
cat(sprintf(
  "Fresh R startup: library(INLA) = %.3f s, loadNamespace('fmesher') = %.3f s (%.0f%%)\n",
  t_lib_inla, t_lib_fm, 100 * t_lib_fm / t_lib_inla
))

## =============================================================================
## 4 --- pc-bym.R:106 Q[idx, idx] <- QQ when adjust.for.con.comp = FALSE
## =============================================================================

cat("\n=== 4. pc-bym.R:106 adjust.for.con.comp = FALSE ===\n")
n_b <- 20000L
i_b <- seq_len(n_b - 1L)
Q_b <- sparseMatrix(i = c(i_b, i_b + 1L), j = c(i_b + 1L, i_b), x = -1, dims = c(n_b, n_b))
diag(Q_b) <- -rowSums(Q_b)
Q_b <- INLA::inla.as.sparse(Q_b)
idx_b <- which(diag(Q_b) > 0)
QQ_b <- 2.0 * INLA::inla.as.sparse(Q_b[idx_b, idx_b, drop = FALSE])
t_sub <- system.time({ Q_tmp <- Q_b; Q_tmp[idx_b, idx_b] <- QQ_b })[["elapsed"]]
t_mul <- system.time({ Q_tmp2 <- Q_b; Q_tmp2@x <- 2.0 * Q_tmp2@x })[["elapsed"]]
cat(sprintf(
  "pc-bym.R:106 Q[idx, idx] <- QQ (n=20k): cur = %.3f s, triplet scale = %.4f s (%.0fx)\n",
  t_sub, t_mul, t_sub / max(t_mul, 1e-5)
))
