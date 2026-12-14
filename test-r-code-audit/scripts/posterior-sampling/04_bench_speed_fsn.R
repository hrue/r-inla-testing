################################################################################
#
# Benchmark speed.fsn() (skew-normal correction inside inla.posterior.sample)
# current version (one splinefun call per element) versus a version that calls
# each skewness group's spline once on the whole group. Inputs are taken from
# config 1 of the classic-mode Poisson fit (19202 nodes).
#
################################################################################

## ----- Configuration ----------------------------------------------------------
suppressPackageStartupMessages(library(INLA))
out_dir <- "/private/tmp/claude-501/s/600391098748/scratchpad/audit/posterior-sampling"
repo_r <- "/Users/haziqj/GitHub/r-inla/.claude/worktrees/r-inla-speed-audit-42a1c5/rinla/R"
e <- new.env(parent = asNamespace("INLA"))
sys.source(file.path(repo_r, "posterior.sample.R"), envir = e)
fit <- readRDS(file.path(out_dir, "fit_pois_classic.rds"))
n_cols <- 15L  # about 1000 samples / 69 configs

## ----- Proposed replacement ---------------------------------------------------
speed_fsn_new <- function(s, x, skew, fun.splines, deriv = 0) {
  skew.unique <- unique(skew)
  skew.ind <- findInterval(skew.unique, s)
  grp <- match(skew, skew.unique)
  rows_by_grp <- split(seq_along(skew), grp)
  if (is.matrix(x)) {
    res <- matrix(0.0, nrow(x), ncol(x))
    for (g in names(rows_by_grp)) {
      i <- as.integer(g)
      rows <- rows_by_grp[[g]]
      res[rows, ] <- fun.splines[[skew.ind[i]]](x[rows, , drop = FALSE])
    }
  } else {
    res <- numeric(length(x))
    for (g in names(rows_by_grp)) {
      i <- as.integer(g)
      rows <- rows_by_grp[[g]]
      res[rows] <- fun.splines[[skew.ind[i]]](x[rows], deriv = deriv)
    }
  }
  res
}

## ----- Inputs exactly as in inla.posterior.sample() ---------------------------
e$inla.create.sn.cache()
sh <- get("sn.cache", envir = INLA:::inla.get.inlaEnv())
cs <- fit$misc$configs
k <- 1
mean_ga <- cs$config[[k]]$mean
mean_sn <- cs$config[[k]]$improved.mean
sigma <- sqrt(diag(cs$config[[k]]$Qinv))
val_max <- (mean_ga - mean_sn) / sigma
skew <- cs$config[[k]]$skewness
skew[is.na(skew)] <- 0
skew <- round(skew, digits = sh$dig)
s_new <- round(sh$s, digits = sh$dig)
skew <- pmax(-max(s_new), pmin(max(s_new), skew))
zero_not <- which(skew != 0)
cat("non-zero skewness nodes:", length(zero_not), " unique values:",
    length(unique(skew[zero_not])), "\n")
set.seed(1)
x_mat <- matrix(rnorm(length(zero_not) * n_cols), length(zero_not), n_cols)

## ----- Correctness ------------------------------------------------------------
old_d <- sh$speed.fsn(s_new, val_max[zero_not], skew[zero_not], sh$skew.splines.jac, deriv = 1)
new_d <- speed_fsn_new(s_new, val_max[zero_not], skew[zero_not], sh$skew.splines.jac, deriv = 1)
old_p <- sh$speed.fsn(s_new, val_max[zero_not], skew[zero_not], sh$skew.splines.jac)
new_p <- speed_fsn_new(s_new, val_max[zero_not], skew[zero_not], sh$skew.splines.jac)
old_q <- sh$speed.fsn(s_new, x_mat, skew[zero_not], sh$skew.splines)
new_q <- speed_fsn_new(s_new, x_mat, skew[zero_not], sh$skew.splines)
cat("identical dsn:", identical(old_d, new_d), " psn:", identical(old_p, new_p),
    " qsn:", identical(old_q, new_q), "\n")

## ----- Timing (one config) ----------------------------------------------------
tm <- function(expr, reps = 3) {
  ex <- substitute(expr)
  pf <- parent.frame()
  median(replicate(reps, system.time(eval(ex, pf))[["elapsed"]]))
}
t_old_dp <- tm({
  sh$speed.fsn(s_new, val_max[zero_not], skew[zero_not], sh$skew.splines.jac, deriv = 1)
  sh$speed.fsn(s_new, val_max[zero_not], skew[zero_not], sh$skew.splines.jac)
})
t_new_dp <- tm({
  speed_fsn_new(s_new, val_max[zero_not], skew[zero_not], sh$skew.splines.jac, deriv = 1)
  speed_fsn_new(s_new, val_max[zero_not], skew[zero_not], sh$skew.splines.jac)
}, 20)
t_old_q <- tm(sh$speed.fsn(s_new, x_mat, skew[zero_not], sh$skew.splines))
t_new_q <- tm(speed_fsn_new(s_new, x_mat, skew[zero_not], sh$skew.splines), 20)
cat(sprintf("dsn+psn per config: old %.3f s, new %.4f s, ratio %.0fx\n",
            t_old_dp, t_new_dp, t_old_dp / t_new_dp))
cat(sprintf("qsn (%d x %d) per config: old %.3f s, new %.4f s, ratio %.0fx\n",
            length(zero_not), n_cols, t_old_q, t_new_q, t_old_q / t_new_q))
cat(sprintf("extrapolated to %d configs: old %.1f s, new %.2f s\n", cs$nconfig,
            cs$nconfig * (t_old_dp + t_old_q), cs$nconfig * (t_new_dp + t_new_q)))
