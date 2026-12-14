## Verify ps-speed-fsn-per-element-splines: identity on edge cases and real
## inputs, and end-to-end inla.posterior.sample timing with only speed.fsn
## swapped.
suppressPackageStartupMessages(library(INLA))
inla.setOption(num.threads = "2:1")
out <- "/private/tmp/claude-501/s/600391098748/scratchpad/audit/verify-posterior-sampling"
repo_r <- "/Users/haziqj/GitHub/r-inla/.claude/worktrees/r-inla-speed-audit-42a1c5/rinla/R"
e <- new.env(parent = asNamespace("INLA"))
sys.source(file.path(repo_r, "posterior.sample.R"), envir = e)
env <- INLA:::inla.get.inlaEnv()
if (exists("sn.cache", envir = env)) rm("sn.cache", envir = env)
cat("sn.cache build time:", system.time(e$inla.create.sn.cache())[["elapsed"]], "\n")
sh <- get("sn.cache", envir = env)
old_fsn <- sh$speed.fsn

new_fsn <- function(s, x, skew, fun.splines, deriv = 0) {
  skew.unique <- unique(skew)
  skew.ind <- findInterval(skew.unique, s)
  rows.by.grp <- split(seq_along(skew), match(skew, skew.unique))
  if (is.matrix(x)) {
    res <- matrix(0.0, nrow(x), ncol(x))
    for (g in names(rows.by.grp)) {
      rows <- rows.by.grp[[g]]
      res[rows, ] <- fun.splines[[skew.ind[as.integer(g)]]](x[rows, , drop = FALSE])
    }
  } else {
    res <- numeric(length(x))
    for (g in names(rows.by.grp)) {
      rows <- rows.by.grp[[g]]
      res[rows] <- fun.splines[[skew.ind[as.integer(g)]]](x[rows], deriv = deriv)
    }
  }
  res
}

s_new <- round(sh$s, 2)
chk <- function(x, skew, lab) {
  r <- c(
    q = identical(old_fsn(s_new, x, skew, sh$skew.splines), new_fsn(s_new, x, skew, sh$skew.splines)))
  if (!is.matrix(x)) {
    r <- c(r,
      p = identical(old_fsn(s_new, x, skew, sh$skew.splines.jac), new_fsn(s_new, x, skew, sh$skew.splines.jac)),
      d = identical(old_fsn(s_new, x, skew, sh$skew.splines.jac, deriv = 1),
                    new_fsn(s_new, x, skew, sh$skew.splines.jac, deriv = 1)))
  }
  cat(sprintf("%-40s %s\n", lab, paste(names(r), r, collapse = " ")))
}
set.seed(1)
## ----- Edge cases
chk(rnorm(1), 0.13, "length-1 vector")
chk(matrix(rnorm(1), 1, 1), 0.13, "1x1 matrix")
chk(matrix(rnorm(5), 5, 1), c(0.1, 0.2, 0.1, -0.3, 0.2), "5x1 matrix (n.idx=1)")
chk(matrix(rnorm(15), 1, 15), 0.4, "1x15 matrix")
chk(matrix(rnorm(40), 8, 5), rep(-0.05, 8), "single group 8x5")
chk(matrix(rnorm(40), 8, 5), c(0.01, -0.01, 0.5, -0.5, 0.99, -0.99, 0.2, 0.01), "singleton groups")
chk(c(rnorm(5), NA, NaN), c(0.1, 0.1, 0.2, 0.3, -0.1, 0.1, 0.2), "vector with NA/NaN x")
kn <- seq(-4, 4, length.out = 50)
chk(matrix(rep(kn, 3), 50, 3), rep(0.2, 50), "x exactly at knots, one group")
chk(kn, rep(c(0.2, -0.3), 25), "x at knots, two groups vector")
chk(matrix(rnorm(30, sd = 10), 10, 3), rep(0.3, 10), "x outside [-4,4]")

## ----- Real config inputs from the small classic fit (default strategy)
fc <- readRDS(file.path(out, "fit_classic_small.rds"))
cs <- fc$misc$configs
tm <- function(expr, reps = 5) {
  ex <- substitute(expr); pf <- parent.frame()
  median(replicate(reps, system.time(eval(ex, pf))[["elapsed"]]))
}
prep <- function(cs, k, ncol) {
  sk <- cs$config[[k]]$skewness; sk[is.na(sk)] <- 0
  sk <- round(sk, 2); sk <- pmax(-0.99, pmin(0.99, sk))
  zn <- which(sk != 0)
  vm <- (cs$config[[k]]$mean - cs$config[[k]]$improved.mean) / sqrt(diag(cs$config[[k]]$Qinv))
  list(sk = sk[zn], vm = vm[zn], X = matrix(rnorm(length(zn) * ncol), length(zn), ncol))
}
for (k in c(1, 30)) {
  p <- prep(cs, k, 15)
  chk(p$vm, p$sk, sprintf("small classic cfg %d vec (%d)", k, length(p$sk)))
  chk(p$X, p$sk, sprintf("small classic cfg %d mat", k))
}
p <- prep(cs, 1, 15)
to <- tm(old_fsn(s_new, p$X, p$sk, sh$skew.splines), 3)
tn <- tm(new_fsn(s_new, p$X, p$sk, sh$skew.splines), 20)
cat(sprintf("small classic qsn %dx15: old %.4f new %.4f ratio %.1f\n", length(p$sk), to, tn, to / tn))

## ----- End-to-end on the small classic fit, only speed.fsn swapped
run_ps <- function(fsn, n, ...) {
  sh2 <- sh; sh2$speed.fsn <- fsn; assign("sn.cache", sh2, envir = env)
  set.seed(42)
  tt <- system.time(r <- e$inla.posterior.sample(n, fc, seed = 123L, ...))[["elapsed"]]
  list(t = tt, r = r)
}
for (n in c(100L, 1000L)) {
  a <- run_ps(old_fsn, n); b <- run_ps(new_fsn, n)
  cat(sprintf("small classic ps n=%d: old %.2f s new %.2f s ratio %.2f identical=%s\n",
              n, a$t, b$t, a$t / b$t, identical(a$r, b$r)))
}
a <- run_ps(old_fsn, 200L, selection = list(g = 1:50, tt = 1:10))
b <- run_ps(new_fsn, 200L, selection = list(g = 1:50, tt = 1:10))
cat("selection identical:", identical(a$r, b$r), "\n")
Rprof(file.path(out, "v02.rprof"), interval = 0.01)
a <- run_ps(old_fsn, 1000L)
Rprof(NULL)
sp <- summaryRprof(file.path(out, "v02.rprof"))
cat("old ps n=1000 R CPU", sp$sampling.time, " in speed.fsn-ish (FUN under lapply):\n")
print(head(sp$by.total[, 1:2], 12))
assign("sn.cache", sh, envir = env)
