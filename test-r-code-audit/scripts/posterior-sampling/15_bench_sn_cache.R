################################################################################
#
# Benchmark inla.create.sn.cache() (one-off per session, first skew-corrected
# inla.posterior.sample call). The repository version rebuilds the same 50
# column splines inside each of the 2 x 199 calls of skew.spline.al(). The
# proposed version builds them once and evaluates each at all skewness values
# in one call. The spline coefficients are compared with identical().
#
################################################################################

## ----- Configuration ----------------------------------------------------------
suppressPackageStartupMessages(library(INLA))
repo_r <- "/Users/haziqj/GitHub/r-inla/.claude/worktrees/r-inla-speed-audit-42a1c5/rinla/R"
e <- new.env(parent = asNamespace("INLA"))
sys.source(file.path(repo_r, "posterior.sample.R"), envir = e)
inla_env <- INLA:::inla.get.inlaEnv()

## ----- Proposed spline construction (given the same tabulated values) ---------
build_splines_new <- function(s, s.pos, points, store.qsn, store.jac) {
  col_q <- lapply(seq_len(ncol(store.qsn)), function(j) splinefun(s.pos, store.qsn[, j]))
  col_j <- lapply(seq_len(ncol(store.jac)), function(j) splinefun(s, store.jac[, j]))
  ## rows = skewness values, columns = the 50 points
  ## scalar evaluation on purpose: the points s are the knots of col_j, and a
  ## vectorised call can pick the neighbouring interval at an exact knot
  tab_q <- vapply(col_q, function(f) vapply(abs(s), f, numeric(1)), numeric(length(s)))
  tab_j <- vapply(col_j, function(f) vapply(s, f, numeric(1)), numeric(length(s)))
  sk_q <- vector("list", length(s))
  sk_j <- vector("list", length(s))
  for (i in seq_along(s)) {
    rq <- tab_q[i, ]
    if (s[i] < 0) {
      ## anti-symmetry, using the ordering of this call's own first row
      rq <- -1 * rq[order(-rq)]
    }
    sk_q[[i]] <- splinefun(points, rq)
    sk_j[[i]] <- splinefun(points, tab_j[i, ])
  }
  list(skew.splines = sk_q, skew.splines.jac = sk_j)
}

## ----- Time the repository version and extract its tables ---------------------
t_old <- system.time(e$inla.create.sn.cache())[["elapsed"]]
old <- get("sn.cache", envir = inla_env)
s <- old$s
s.pos <- seq(0, 0.99, by = 0.01)
points <- seq(-4, 4, length.out = 50)
t_tab <- system.time({
  sn.map <- function(s, mu, sigma) {
    ## verbatim from inla.create.sn.cache()
    s[which(is.na(s))] <- 0
    delta <- sign(s) * sqrt((pi / 2) * (abs(s)^(2 / 3) / (((4 - pi) / 2)^(2 / 3) + abs(s)^(2 / 3))))
    alpha <- delta / sqrt(1 - delta^2)
    xi <- mu - delta * sqrt((2 * sigma^2) / (pi - 2 * delta^2))
    omega <- sqrt((pi * sigma^2) / (pi - 2 * delta^2))
    return(list(alpha = alpha, xi = xi, omega = omega))
  }
  p <- sn.map(s, mu = rep(0, length(s)), sigma = rep(1, length(s)))
  store.jac <- t(vapply(seq_along(s), function(i)
    sn::psn(points, xi = p$xi[i], omega = p$omega[i], alpha = p$alpha[i]), numeric(50)))
  ip <- which(s >= 0)
  store.qsn <- t(vapply(ip, function(i)
    sn::qsn(pnorm(points), xi = p$xi[i], omega = p$omega[i], alpha = p$alpha[i]), numeric(50)))
})[["elapsed"]]
t_spl <- system.time(new <- build_splines_new(s, s.pos, points, store.qsn, store.jac))[["elapsed"]]

## ----- Compare spline coefficients --------------------------------------------
coef_of <- function(f) environment(f)$z
same_q <- identical(lapply(old$skew.splines, coef_of), lapply(new$skew.splines, coef_of))
same_j <- identical(lapply(old$skew.splines.jac, coef_of), lapply(new$skew.splines.jac, coef_of))
cat(sprintf("sn.cache: old %.2f s; new = tables %.2f s + splines %.3f s = %.2f s; ratio %.1fx\n",
            t_old, t_tab, t_spl, t_tab + t_spl, t_old / (t_tab + t_spl)))
cat("identical spline coefficients: qsn", same_q, " jac", same_j, "\n")
if (!same_q) print(all.equal(lapply(old$skew.splines, coef_of), lapply(new$skew.splines, coef_of)))
