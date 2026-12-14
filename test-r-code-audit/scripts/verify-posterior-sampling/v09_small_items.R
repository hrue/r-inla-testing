## Verify the low-impact items: hyperpar.sample apply, nmix loop, knmodels
## Kronecker, posterior.sample.eval named-row subset.
suppressPackageStartupMessages({library(INLA); library(Matrix)})
inla.setOption(num.threads = "2:1")
out <- "/private/tmp/claude-501/s/600391098748/scratchpad/audit/verify-posterior-sampling"
aud <- "/private/tmp/claude-501/s/600391098748/scratchpad/audit/posterior-sampling"
repo_r <- "/Users/haziqj/GitHub/r-inla/.claude/worktrees/r-inla-speed-audit-42a1c5/rinla/R"
tm <- function(expr) { ex <- substitute(expr); pf <- parent.frame(); system.time(eval(ex, pf))[["elapsed"]] }
## ----- hyperpar.sample on a real fit (patched body)
eo <- new.env(parent = asNamespace("INLA")); sys.source(file.path(repo_r, "sampler.R"), envir = eo)
en <- new.env(parent = asNamespace("INLA")); sys.source(file.path(repo_r, "sampler.R"), envir = en)
src <- deparse(en$inla.hyperpar.sample)
i1 <- grep("theta <- apply(z, 1L", src, fixed = TRUE)
i2 <- grep("theta <- matrix(theta, ns, p)", src, fixed = TRUE) + 1
src <- c(src[1:(i1 - 1)], "theta <- z %*% t(A) + rep(result$misc$theta.mode, each = ns)", src[(i2 + 1):length(src)])
en$inla.hyperpar.sample <- eval(parse(text = src), envir = en)
fp <- readRDS(file.path(out, "fit_compact_small.rds"))
for (imp in c(TRUE, FALSE)) for (ns in c(1L, 7L, 20000L)) {
  set.seed(3); a <- eo$inla.hyperpar.sample(ns, fp, improve.marginals = imp)
  set.seed(3); b <- en$inla.hyperpar.sample(ns, fp, improve.marginals = imp)
  cat(sprintf("hyperpar.sample ns=%d improve=%s identical=%s all.equal=%s\n", ns, imp, identical(a, b), isTRUE(all.equal(a, b))))
}
fp1 <- fp; fp1$misc$cov.intern.eigenvectors <- matrix(1); fp1$misc$cov.intern.eigenvalues <- 0.3
fp1$misc$theta.mode <- 1.2; fp1$misc$to.theta <- fp$misc$to.theta[1]; fp1$misc$from.theta <- fp$misc$from.theta[1]
fp1$internal.marginals.hyperpar <- fp$internal.marginals.hyperpar[1]; fp1$misc$stdev.corr.positive <- fp$misc$stdev.corr.positive[1]
fp1$misc$stdev.corr.negative <- fp$misc$stdev.corr.negative[1]
set.seed(3); a <- try(eo$inla.hyperpar.sample(50, fp1, improve.marginals = FALSE))
set.seed(3); b <- try(en$inla.hyperpar.sample(50, fp1, improve.marginals = FALSE))
cat("p = 1 identical:", identical(a, b), "\n")
set.seed(3); to <- tm(eo$inla.hyperpar.sample(1e5, fp)); tn <- tm(en$inla.hyperpar.sample(1e5, fp))
cat(sprintf("hyperpar.sample 1e5 (p=2, improve.marginals=TRUE): old %.3f new %.3f\n", to, tn))
set.seed(3); to <- tm(eo$inla.hyperpar.sample(1e5, fp, improve.marginals = FALSE)); tn <- tm(en$inla.hyperpar.sample(1e5, fp, improve.marginals = FALSE))
cat(sprintf("hyperpar.sample 1e5 (improve=FALSE): old %.3f new %.3f\n", to, tn))

## ----- nmix core with the real summary code, incl. Mode
set.seed(4)
n_data <- 800; S <- 2000
X <- cbind(X1 = 1, X2 = rnorm(n_data), X3 = rnorm(n_data))
H <- matrix(rnorm(S * 3, sd = 0.3), S, 3, dimnames = list(paste0("sample:", 1:S), c("a", "b", "c")))
Mode <- function(x) { ux <- unique(x); ux[which.max(tabulate(match(x, ux)))] }
old <- function() {
  fpz <- matrix(-1, n_data, S)
  for (i in 1:n_data) { obs <- X[i, ]; for (j in 1:S) { post <- H[j, ]; fpz[i, j] <- sum(obs * post) } }
  fpz <- as.data.frame(fpz); row.names(fpz) <- NULL; names(fpz) <- rownames(H); fpz <- exp(fpz)
  med <- round(apply(fpz, 1, median), 4)
  data.frame(mean.lambda = round(rowMeans(fpz), 4), sd.lambda = round(apply(fpz, 1, sd), 4),
    quant025.lambda = round(apply(fpz, 1, quantile, probs = 0.025), 4),
    median.lambda = round(apply(fpz, 1, quantile, probs = 0.5), 4),
    quant975.lambda = round(apply(fpz, 1, quantile, probs = 0.975), 4),
    mode.lambda = round(apply(fpz, 1, Mode), 4))
}
new <- function() {
  fpz <- exp(tcrossprod(X, H)); dimnames(fpz) <- NULL
  q <- apply(fpz, 1, quantile, probs = c(0.025, 0.5, 0.975), names = FALSE)
  data.frame(mean.lambda = round(rowMeans(fpz), 4), sd.lambda = round(apply(fpz, 1, sd), 4),
    quant025.lambda = round(q[1, ], 4), median.lambda = round(q[2, ], 4), quant975.lambda = round(q[3, ], 4),
    mode.lambda = round(apply(fpz, 1, Mode), 4))
}
to <- tm(a <- old()); tn <- tm(b <- new())
cat(sprintf("nmix %dx%d: old %.2f new %.2f ratio %.0fx identical=%s all.equal=%s\n", n_data, S, to, tn, to / tn, identical(a, b), isTRUE(all.equal(a, b))))
## ----- knmodels
kn_new <- function(graph, m, type = 4, intercept = 0, tau.t = 1, phi.t = 0.7, tau.s = 1, phi.s = 0.7, tau.st = 1) {
  ## same as source except the spacetime draw
  R.t <- crossprod(diff(Diagonal(m), lag = 1, differences = 1))
  R.t <- inla.scale.model(R.t, constr = list(A = matrix(1, 1, m), e = 0)); ev.t <- eigen(as.matrix(R.t))
  graph <- inla.graph2matrix(graph); n <- nrow(graph)
  R.s <- inla.scale.model(Diagonal(n, colSums(graph)) - graph, constr = list(A = matrix(1, 1, n), e = 0)); ev.s <- eigen(as.matrix(R.s))
  qs <- function(ev) { jj <- which(ev$values > sqrt(.Machine$double.eps)); y <- rnorm(length(jj), 0, 1 / sqrt(ev$values[jj])); colSums(t(ev$vectors[, jj]) * y) }
  t.str <- qs(ev.t); t.iid <- rnorm(m); s.iid <- rnorm(n); s.str <- qs(ev.s)
  vals <- switch(type, rep(1, m * n), rep(ev.t$values, each = n), rep(ev.s$values, m), rep(ev.t$values, each = n) * rep(ev.s$values, m))
  jj <- which(vals > sqrt(.Machine$double.eps)); Y <- numeric(n * m); Y[jj] <- rnorm(length(jj), 0, 1 / sqrt(vals[jj])); dim(Y) <- c(n, m)
  x <- switch(type, as.vector(Y), as.vector(Y %*% t(ev.t$vectors)), as.vector(ev.s$vectors %*% Y), as.vector(ev.s$vectors %*% Y %*% t(ev.t$vectors)))
  x / sqrt(tau.st)
}
nr <- 12; G <- as(kronecker(Diagonal(nr), bandSparse(nr, k = c(-1, 1))) + kronecker(bandSparse(nr, k = c(-1, 1)), Diagonal(nr)), "CsparseMatrix")
for (ty in 1:4) {
  set.seed(9); to <- tm(a <- inla.knmodels.sample(G, m = 20, type = ty)$x$spacetime)
  set.seed(9); tn <- tm(b <- kn_new(G, m = 20, type = ty))
  cat(sprintf("knmodels type %d (n=%d, m=20): old %.3f s new %.3f s all.equal=%s maxdiff=%.2g\n", ty, nr^2, to, tn, isTRUE(all.equal(a, b)), max(abs(a - b))))
}
## ----- posterior.sample.eval
set.seed(1); smp <- inla.posterior.sample(1000, fp, seed = 5L)
ct <- attr(smp, ".contents")
ev_new <- function(fun, samples) {
  contents <- attr(samples, ".contents")
  tag.idx <- lapply(seq_along(contents$tag), function(i) contents$start[i]:(contents$start[i] + contents$length[i] - 1))
  my.fun <- function(a.sample, .fun) {
    env <- new.env(); assign("theta", as.vector(a.sample$hyperpar), envir = env)
    lat <- a.sample$latent
    for (i in seq_along(contents$tag)) assign(contents$tag[i], as.vector(lat[tag.idx[[i]]]), envir = env)
    if (exists("(Intercept)", envir = env)) assign("Intercept", get("(Intercept)", envir = env), envir = env)
    parent.env(env) <- .GlobalEnv; environment(.fun) <- env; .fun()
  }
  ret <- lapply(samples, my.fun, .fun = fun)
  ns <- length(ret); nm <- names(ret[[1]]); ret <- matrix(unlist(ret), ncol = ns)
  colnames(ret) <- paste0("sample:", 1:ns); rownames(ret) <- if (!is.null(nm)) nm else paste0("fun[", seq_len(nrow(ret)), "]"); ret
}
f1 <- function() exp(Intercept + g[1:20])
f2 <- function() sum(Predictor)
to <- tm(a <- inla.posterior.sample.eval(f1, smp)); tn <- tm(b <- ev_new(f1, smp))
cat(sprintf("eval f1 1000 samples: old %.3f new %.3f identical=%s\n", to, tn, identical(a, b)))
to <- tm(a <- inla.posterior.sample.eval(f2, smp)); tn <- tm(b <- ev_new(f2, smp))
cat(sprintf("eval f2 1000 samples: old %.3f new %.3f identical=%s; latent length %d\n", to, tn, identical(a, b), nrow(smp[[1]]$latent)))
