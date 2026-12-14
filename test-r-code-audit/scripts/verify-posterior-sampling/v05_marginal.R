## Verify tmarginal / mmarginal / zmarginal findings: identity, edge cases,
## Deriv-cache staleness, and timings split into safe parts versus the cache.
suppressPackageStartupMessages(library(INLA))
out <- "/private/tmp/claude-501/s/600391098748/scratchpad/audit/verify-posterior-sampling"
aud <- "/private/tmp/claude-501/s/600391098748/scratchpad/audit/posterior-sampling"
repo_r <- "/Users/haziqj/GitHub/r-inla/.claude/worktrees/r-inla-speed-audit-42a1c5/rinla/R"
mk <- function(extra = NULL) {
  e <- new.env(parent = asNamespace("INLA"))
  sys.source(file.path(repo_r, "marginal.R"), envir = e)
  if (!is.null(extra)) sys.source(extra, envir = e)
  e
}
eo <- mk(); en <- mk(file.path(aud, "marginal_new.R"))
## safe variant: new helpers, but no cross-call cache (Deriv every call), and
## vectorised numDeriv fallback
es <- mk(file.path(aud, "marginal_new.R"))
es$inla.deriv.func <- function(fun, step.size = .Machine[["double.eps"]]^(1.0 / 4.0)) {
  func <- match.fun(fun)
  fd <- try(Deriv::Deriv(func, names(formals(func))[[1L]]), silent = TRUE)
  if (!inherits(fd, "try-error")) return(fd)
  function(x) if (length(func(x)) == length(x)) numDeriv::grad(func, x) else
    unlist(lapply(x, function(xi) numDeriv::grad(func, xi)))
}
environment(es$inla.deriv.func) <- es
fit <- readRDS(file.path(out, "fit_compact_small.rds"))
ms <- fit$marginals.random$g
cat("marginals:", length(ms), " points each:", nrow(ms[[1]]), "\n")
m1 <- ms[[1]]
ml <- list(x = m1[, 1], y = m1[, 2])
mna <- m1; mna[5, 2] <- NA
expit <- function(x) exp(x) / (1 + exp(x))
fns <- list(exp = exp, dec = function(x) exp(-x), plogis = plogis, expit = expit,
            invlogit = function(x) inla.link.invlogit(x), sq = function(x) x^3)
for (nm in names(fns)) for (mm in list(m1, ml, mna)) for (meth in c("quantile", "linear")) {
  a <- try(eo$inla.tmarginal(fns[[nm]], mm, method = meth), silent = TRUE)
  b <- try(en$inla.tmarginal(fns[[nm]], mm, method = meth), silent = TRUE)
  b2 <- try(en$inla.tmarginal(fns[[nm]], mm, method = meth), silent = TRUE)  # cache hit
  if (!identical(a, b) || !identical(a, b2)) cat("tmarginal MISMATCH", nm, meth, class(mm), "\n")
}
cat("tmarginal identity loop done\n")
xs <- list(c(-10, 0, 0.1, 10), range(m1[, 1]), m1[, 1], 0.3)
for (x in xs) for (lg in c(FALSE, TRUE))
  if (!identical(eo$inla.dmarginal(x, m1, log = lg), en$inla.dmarginal(x, m1, log = lg))) cat("dmarginal MISMATCH\n")
cat("dmarginal empty x: old:", class(try(eo$inla.dmarginal(numeric(0), m1), silent = TRUE)),
    " new:", deparse(try(en$inla.dmarginal(numeric(0), m1), silent = TRUE)), "\n")
cat("dmarginal NA x: old err:", inherits(try(eo$inla.dmarginal(c(0, NA), m1), silent = TRUE), "try-error"),
    " new err:", inherits(try(en$inla.dmarginal(c(0, NA), m1), silent = TRUE), "try-error"), "\n")
idm <- all(vapply(ms[1:300], function(m) identical(eo$inla.mmarginal(m), en$inla.mmarginal(m)), NA))
idz <- all(vapply(ms[1:300], function(m) identical(eo$inla.zmarginal(m, TRUE), en$inla.zmarginal(m, TRUE)), NA))
cat("mmarginal identical (300):", idm, " zmarginal identical (300):", idz, "\n")
## numDeriv vectorised vs per element
x <- eo$inla.qmarginal((1:2048) / 2049, m1)
cat("numDeriv vec identical:", identical(numDeriv::grad(plogis, x),
    unlist(lapply(x, function(xi) numDeriv::grad(plogis, xi)))), "\n")

## ----- Staleness of the cross-call Deriv cache
g <- function(x) exp(x)
f <- function(x) 2 * g(x)
environment(f) <- globalenv(); assign("g", g, globalenv())
a1 <- en$inla.tmarginal(f, m1)
assign("g", function(x) x^3, globalenv())
a2 <- en$inla.tmarginal(f, m1); b2 <- eo$inla.tmarginal(f, m1)
cat("after redefining g: new == old ?", identical(a2, b2), " max rel diff y:",
    signif(max(abs(a2[, 2] - b2[, 2]) / b2[, 2]), 3), "\n")

## ----- Timings
tm <- function(expr) { ex <- substitute(expr); pf <- parent.frame(); system.time(eval(ex, pf))[["elapsed"]] }
N <- 600
ss <- ms[1:N]
for (nm in c("exp", "expit")) {
  fn <- fns[[nm]]
  to <- tm(lapply(ss, function(m) eo$inla.tmarginal(fn, m)))
  tn <- tm(lapply(ss, function(m) en$inla.tmarginal(fn, m)))
  ts <- tm(lapply(ss, function(m) es$inla.tmarginal(fn, m)))
  cat(sprintf("tmarginal(%s) x%d: old %.2f  new(cache) %.2f  safe(no cache) %.2f  -> %.1fx / %.1fx\n",
              nm, N, to, tn, ts, to / tn, to / ts))
}
to <- tm(lapply(ss, function(m) eo$inla.tmarginal(function(x) exp(x), m)))
ts <- tm(lapply(ss, function(m) es$inla.tmarginal(function(x) exp(x), m)))
cat(sprintf("tmarginal(inline closure) x%d: old %.2f safe %.2f -> %.1fx\n", N, to, ts, to / ts))
fn <- fns$invlogit
to <- tm(lapply(ss[1:40], function(m) eo$inla.tmarginal(fn, m)))
ts <- tm(lapply(ss[1:40], function(m) es$inla.tmarginal(fn, m)))
cat(sprintf("tmarginal(invlogit, numDeriv path) x40: old %.2f safe %.2f -> %.1fx\n", to, ts, to / ts))
to <- tm(lapply(ss, eo$inla.mmarginal)); tn <- tm(lapply(ss, en$inla.mmarginal))
cat(sprintf("mmarginal x%d: old %.2f new %.2f -> %.1fx (%.2f ms/marg old)\n", N, to, tn, to / tn, 1000 * to / N))
to <- tm(lapply(ss, eo$inla.zmarginal, silent = TRUE)); tn <- tm(lapply(ss, en$inla.zmarginal, silent = TRUE))
cat(sprintf("zmarginal x%d: old %.2f new %.2f -> %.2fx (%.2f ms/marg old)\n", N, to, tn, to / tn, 1000 * to / N))
to <- tm(lapply(ss, function(m) eo$inla.dmarginal(m[, 1], m))); tn <- tm(lapply(ss, function(m) en$inla.dmarginal(m[, 1], m)))
cat(sprintf("dmarginal(43 pts) x%d: old %.2f new %.2f\n", N, to, tn))
