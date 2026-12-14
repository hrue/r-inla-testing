################################################################################
#
# Benchmark missed speed-ups in rinla/R/ and Beyond-top-10 ranking candidates.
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
## Missed 1 --- inla.pc.bym.phi() + inla.write.hyper() 20k table: string round-trip
## =============================================================================

cat("\n=== MISSED 1: pc-bym.R:259-295 + sections.R:133-155 ===\n")

e_bym <- make_repo_env(c("pc-bym.R", "sections.R", "utils.R"))

## Simulate the 10000-point table creation + write.hyper parse round-trip
phi.intern <- seq(-15, 12, length.out = 10000L)
log.prior <- -0.5 * phi.intern^2

t_bym_str <- system.time({
  ## pc-bym.R:264 redundant 10k-knot spline + :293-294 paste 20k doubles
  ff.d.core <- splinefun(phi.intern, log.prior)
  tbl <- paste(c("table:", cbind(phi.intern, log.prior)), sep = "", collapse = " ")
  ## sections.R:133-155 5 regexes + strsplit + as.numeric
  tmp.prior <- gsub("\n", "", tbl)
  tmp.prior <- gsub("^[ \t]+", "", tmp.prior)
  tmp.prior <- gsub(";*[ \t]*$", "", tmp.prior)
  tmp.prior <- gsub("return[ \t]+\\(", "return(", tmp.prior)
  tab <- substr(tmp.prior, nchar("table:") + 1L, nchar(tmp.prior))
  xy <- as.numeric(unlist(strsplit(tab, "[ \t\n\r]+")))
  xy <- xy[!is.na(xy)]
  nxy <- length(xy) %/% 2L
  xx <- xy[1:nxy]
  yy <- xy[1:nxy + nxy]
  fn <- file.path(tmp_dir, "bym_tbl1.dat")
  INLA:::inla.write.fmesher.file(matrix(c(xx, yy), ncol = 2L), filename = fn)
})[["elapsed"]]

t_bym_bin <- system.time({
  fn2 <- file.path(tmp_dir, "bym_tbl2.dat")
  INLA:::inla.write.fmesher.file(cbind(phi.intern, log.prior), filename = fn2)
})[["elapsed"]]

cat(sprintf(
  "bym2 PC-prior table (10k pts): string round-trip = %.3f s, direct binary = %.4f s (%.0fx)\n",
  t_bym_str, t_bym_bin, t_bym_str / max(t_bym_bin, 1e-5)
))

## Also time full inla.pc.bym.phi on Germany graph (n = 544)
g_ger <- system.file("demodata/germany.graph", package = "INLA")
t_ger <- system.time(
  tbl_ger <- e_bym$inla.pc.bym.phi(graph = g_ger, u = 0.5, alpha = 0.5, return.as.table = TRUE)
)[["elapsed"]]
cat(sprintf(
  "inla.pc.bym.phi(Germany, return.as.table=TRUE): %.3f s (nchar = %d)\n",
  t_ger, nchar(tbl_ger)
))

## =============================================================================
## Missed 2 --- inla.cpo() manual refits keep marginals/config/lincombs enabled
## =============================================================================

cat("\n=== MISSED 2: cpo.R:82-99 ===\n")

n_cpo <- 2000L
d_cpo <- data.frame(
  y = rnorm(n_cpo),
  x = rnorm(n_cpo),
  g = rep(1:100, each = 20L)
)
fit_cpo <- inla(
  y ~ x + f(g, model = "iid"),
  data = d_cpo,
  control.compute = list(cpo = TRUE, config = TRUE, return.marginals.predictor = TRUE),
  control.predictor = list(compute = TRUE)
)
## Time 1 manual CPO refit as currently done in cpo.R:85-96 vs stripping unused outputs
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
  r$.args$num.threads <- "1:1"
  rr <- inla.rerun(r, plain = TRUE)$cpo
  list(cpo = rr$cpo[idx], pit = rr$pit[idx], failure = rr$failure[idx])
}
t_cpo_cur <- system.time(c1 <- run_cpo_one(fit_cpo, 1L, strip = FALSE))[["elapsed"]]
t_cpo_new <- system.time(c2 <- run_cpo_one(fit_cpo, 1L, strip = TRUE))[["elapsed"]]
cat(sprintf(
  "1 manual CPO refit (n=2000, config+pred margs): cur = %.3f s, stripped = %.3f s (%.2fx); diff cpo = %.2e, pit = %.2e\n",
  t_cpo_cur, t_cpo_new, t_cpo_cur / t_cpo_new,
  abs(c1$cpo - c2$cpo), abs(c1$pit - c2$pit)
))

## =============================================================================
## Missed 3 --- inla.selection2lincombs() O(n^2) vector/list growth
## =============================================================================

cat("\n=== MISSED 3: posterior.sample.R:1055-1074 ===\n")

e_ps <- make_repo_env(c("posterior.sample.R"))
sel_big <- list(Predictor = 1:5000, u = 1:2000)

t_s2l_cur <- system.time(lc_s1 <- e_ps$inla.selection2lincombs(sel_big))[["elapsed"]]

selection2lincombs_fast <- function(selection = list(), tag.base = ".selection.") {
  nms <- names(selection)
  lens <- lengths(selection)
  total <- sum(lens)
  if (total == 0L) {
    out <- list()
    names(out) <- character(0)
    return(out)
  }
  a_all <- unlist(selection, use.names = FALSE)
  nm_all <- rep(nms, lens)
  lc <- mapply(
    function(nm, aj) {
      llc <- list(list(idx = aj, weight = 1))
      names(llc) <- nm
      list(llc)
    },
    nm_all, a_all,
    SIMPLIFY = FALSE, USE.NAMES = FALSE
  )
  names(lc) <- paste0(tag.base, nm_all, ":", a_all)
  lc
}
t_s2l_new <- system.time(lc_s2 <- selection2lincombs_fast(sel_big))[["elapsed"]]
cat(sprintf(
  "inla.selection2lincombs (7000 entries): cur = %.3f s, fast = %.4f s (%.1fx), identical? %s\n",
  t_s2l_cur, t_s2l_new, t_s2l_cur / max(t_s2l_new, 1e-5), identical(lc_s1, lc_s2)
))

## =============================================================================
## Missed 4 --- inla.rjmarginal.eval() O(p * m) tag scan + unused-tag copies
## =============================================================================

cat("\n=== MISSED 4: jmarginal.R:175-199 & posterior.sample.R:957-982 ===\n")

## Simulate rjmarginal output with 500 distinct tags (e.g. 500 covariates/groups, 1000 rows, 500 samples)
p_tags <- 500L
rnames_rj <- unlist(lapply(seq_len(p_tags), function(k) paste0("v", k, ":", 1:2)))
m_rj <- length(rnames_rj)
ns_rj <- 500L
samp_rj <- list(
  samples = matrix(rnorm(m_rj * ns_rj), nrow = m_rj, ncol = ns_rj,
                   dimnames = list(rnames_rj, paste0("sample:", seq_len(ns_rj)))),
  log.density = rnorm(ns_rj)
)

e_jm <- make_repo_env(c("jmarginal.R"))
t_rj_cur <- system.time(
  res_rj1 <- suppressWarnings(e_jm$inla.rjmarginal.eval(function() v1[1] + v2[1], samp_rj))
)[["elapsed"]]

rjmarginal_eval_fast <- function(fun, samples, ...) {
  stopifnot(all(names(samples) == c("samples", "log.density")))
  tags <- sub(":.*$", "", rownames(samples$samples))
  idx_by_tag <- split(seq_along(tags), tags)
  nms <- names(idx_by_tag)
  ## Only bind tags actually referenced by fun (if no dynamic lookup)
  used <- unique(all.names(body(fun)))
  dynamic <- any(c("get", "mget", "ls", "exists", "eval", "assign") %in% used)
  if (!dynamic) {
    keep <- nms %in% used | (nms == "(Intercept)" & "Intercept" %in% used)
    idx_by_tag <- idx_by_tag[keep]
    nms <- names(idx_by_tag)
  }
  mat <- samples$samples
  ns <- ncol(mat)
  ret <- vector("list", ns)
  env <- new.env(parent = .GlobalEnv)
  environment(fun) <- env
  for (s in seq_len(ns)) {
    col <- mat[, s]
    for (nm in nms) {
      assign(nm, col[idx_by_tag[[nm]]], envir = env)
    }
    if ("(Intercept)" %in% nms) {
      assign("Intercept", env[["(Intercept)"]], envir = env)
    }
    ret[[s]] <- fun(...)
  }
  out <- matrix(unlist(ret, use.names = FALSE), ncol = ns)
  colnames(out) <- paste0("sample:", seq_len(ns))
  rownames(out) <- paste0("fun[", seq_len(nrow(out)), "]")
  out
}
t_rj_new <- system.time(
  res_rj2 <- rjmarginal_eval_fast(function() v1[1] + v2[1], samp_rj)
)[["elapsed"]]
cat(sprintf(
  "inla.rjmarginal.eval (500 tags, 500 samples): cur = %.3f s, fast = %.4f s (%.1fx), identical? %s\n",
  t_rj_cur, t_rj_new, t_rj_cur / max(t_rj_new, 1e-5), identical(res_rj1, res_rj2)
))

## Also check inla.posterior.sample.eval skipping unused huge Predictor vector!
n_lat <- 50000L
ns_pe <- 500L
lat_names <- c(paste0("Predictor:", seq_len(n_lat)), "(Intercept):1", "x:1")
samps_pe <- lapply(seq_len(ns_pe), function(i) {
  list(
    hyperpar = c(prec = 1),
    latent = matrix(rnorm(n_lat + 2L), ncol = 1L, dimnames = list(lat_names, NULL)),
    logdens = list(hyperpar = 0, latent = 0, joint = 0)
  )
})
attr(samps_pe, ".contents") <- list(
  tag = c("Predictor", "(Intercept)", "x"),
  start = c(1L, n_lat + 1L, n_lat + 2L),
  length = c(n_lat, 1L, 1L)
)
t_pe_cur <- system.time(
  pe1 <- e_ps$inla.posterior.sample.eval(function() Intercept + x, samps_pe)
)[["elapsed"]]
eval_pe_fast <- function(fun, samples, ...) {
  contents <- attr(samples, ".contents", exact = TRUE)
  used <- unique(all.names(body(fun)))
  dynamic <- any(c("get", "mget", "ls", "exists", "eval", "assign") %in% used)
  keep <- if (dynamic) {
    seq_along(contents$tag)
  } else {
    which(contents$tag %in% used | (contents$tag == "(Intercept)" & "Intercept" %in% used))
  }
  tag_idx <- lapply(keep, function(i) contents$start[i]:(contents$start[i] + contents$length[i] - 1L))
  tags <- contents$tag[keep]
  has_int <- "(Intercept)" %in% tags
  need_theta <- dynamic || ("theta" %in% used)
  env <- new.env(parent = .GlobalEnv)
  if (!is.null(contents$A) && (dynamic || "A" %in% used)) assign("A", contents$A, envir = env)
  if (!is.null(contents$pA) && (dynamic || "pA" %in% used)) assign("pA", contents$pA, envir = env)
  environment(fun) <- env
  ns <- length(samples)
  ret <- vector("list", ns)
  for (s in seq_len(ns)) {
    sm <- samples[[s]]
    if (need_theta) assign("theta", as.vector(sm$hyperpar), envir = env)
    lat <- sm$latent
    for (j in seq_along(tags)) {
      assign(tags[j], lat[tag_idx[[j]]], envir = env)
    }
    if (has_int) assign("Intercept", env[["(Intercept)"]], envir = env)
    ret[[s]] <- fun(...)
  }
  nm <- names(ret[[1L]])
  out <- matrix(unlist(ret), ncol = ns)
  colnames(out) <- paste0("sample:", seq_len(ns))
  rownames(out) <- if (!is.null(nm)) nm else paste0("fun[", seq_len(nrow(out)), "]")
  out
}
t_pe_new <- system.time(
  pe2 <- eval_pe_fast(function() Intercept + x, samps_pe)
)[["elapsed"]]
cat(sprintf(
  "inla.posterior.sample.eval (50k Predictor unused, 500 samples): cur = %.3f s, fast = %.4f s (%.1fx), identical? %s\n",
  t_pe_cur, t_pe_new, t_pe_cur / max(t_pe_new, 1e-5), identical(pe1, pe2)
))

## =============================================================================
## Missed 5 --- inla.collect.random() & inla.collect.lincomb() summary assembly
## =============================================================================

cat("\n=== MISSED 5: collect.results.R:1910-1965 & 973-1045 ===\n")
## Benchmark summary assembly for a 100k-node random effect (5 quantiles + mode + kld)
n_re <- 100000L
raw_sum <- as.numeric(rbind(seq_len(n_re), rnorm(n_re), runif(n_re)))
raw_q <- as.numeric(rbind(seq_len(n_re) - 1, rep(3, n_re),
                          rep(0.025, n_re), rnorm(n_re),
                          rep(0.5, n_re), rnorm(n_re),
                          rep(0.975, n_re), rnorm(n_re)))
raw_m <- as.numeric(rbind(seq_len(n_re) - 1, rep(1, n_re), rep(0, n_re), rnorm(n_re)))
raw_k <- as.numeric(rbind(seq_len(n_re) - 1, runif(n_re)))

e_cr <- make_repo_env(c("binary.R"))
t_re_cur <- system.time({
  dd <- matrix(raw_sum, ncol = 3L, byrow = TRUE)
  xx <- e_cr$inla.interpret.vector(raw_q)
  qq <- xx[, seq(2L, ncol(xx), by = 2L), drop = FALSE]
  dd <- cbind(dd, t(qq))
  mm <- e_cr$inla.interpret.vector(raw_m)
  dd <- cbind(dd, mm[, seq(2L, ncol(mm), by = 2L)])
  kld1 <- matrix(raw_k, ncol = 2L, byrow = TRUE)
  dd <- cbind(dd, kld1[, 2L, drop = FALSE])
  colnames(dd) <- c("ID", "mean", "sd", "0.025quant", "0.5quant", "0.975quant", "mode", "kld")
  df_cur <- as.data.frame(dd)
})[["elapsed"]]

t_re_new <- system.time({
  s <- raw_sum; dim(s) <- c(3L, n_re)
  q <- raw_q; dim(q) <- c(8L, n_re)
  m <- raw_m; dim(m) <- c(4L, n_re)
  k <- raw_k; dim(k) <- c(2L, n_re)
  df_new <- structure(
    list(
      ID = s[1L, ], mean = s[2L, ], sd = s[3L, ],
      "0.025quant" = q[4L, ], "0.5quant" = q[6L, ], "0.975quant" = q[8L, ],
      mode = m[4L, ], kld = k[2L, ]
    ),
    class = "data.frame",
    row.names = c(NA_integer_, -n_re)
  )
})[["elapsed"]]
cat(sprintf(
  "collect.random summary assembly (100k nodes): cur = %.3f s, fast = %.4f s (%.1fx), identical? %s\n",
  t_re_cur, t_re_new, t_re_cur / max(t_re_new, 1e-5), identical(df_cur, df_new)
))

## =============================================================================
## Ranking check --- Beyond-top-10 contenders (sn.cache, lp.scale, library load)
## =============================================================================

cat("\n=== RANKING CONTENDERS ===\n")
t_sn <- system.time(INLA:::inla.create.sn.cache())[["elapsed"]]
cat(sprintf("inla.create.sn.cache() cost (paid per session in compact mode): %.3f s\n", t_sn))

e_hyp <- make_repo_env(c("control.R", "hyper.R", "models.R"))
t_lps <- median(microbenchmark(e_hyp$inla.set.control.lp.scale.default(), times = 10L)$time) / 1e6
cat(sprintf("inla.set.control.lp.scale.default() per inla() call: %.2f ms\n", t_lps))

cat("\nDone checking missed speed-ups and ranking contenders.\n")
