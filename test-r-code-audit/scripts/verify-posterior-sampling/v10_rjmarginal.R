## Does inla.rjmarginal() in the default compact mode reach speed.fsn? Timing
## with speed.fsn swapped.
suppressPackageStartupMessages(library(INLA))
inla.setOption(num.threads = "2:1")
repo_r <- "/Users/haziqj/GitHub/r-inla/.claude/worktrees/r-inla-speed-audit-42a1c5/rinla/R"
e <- new.env(parent = asNamespace("INLA"))
sys.source(file.path(repo_r, "posterior.sample.R"), envir = e)
sys.source(file.path(repo_r, "jmarginal.R"), envir = e)
env <- INLA:::inla.get.inlaEnv(); e$inla.create.sn.cache(); sh <- get("sn.cache", envir = env)
set.seed(7)
n <- 3000; g <- sample(1500, n, replace = TRUE); tt <- sample(100, n, replace = TRUE); x <- rnorm(n)
y <- rbinom(n, 5, plogis(-0.5 + 0.4 * x + rnorm(1500, sd = 0.8)[g] + cos(tt / 15)))
d <- data.frame(y, x, g, tt)
r <- inla(y ~ 1 + x + f(g, model = "iid") + f(tt, model = "rw1"), family = "binomial", Ntrials = 5, data = d,
          selection = list(g = 1:40, tt = 1:20))
sk <- r$selection$skewness
cat("compact selection skewness: NA share", mean(is.na(sk)), " nonzero(rounded):", sum(round(sk, 2) != 0, na.rm = TRUE), "of", length(sk), "\n")
new_fsn <- function(s, x, skew, fun.splines, deriv = 0) {
  skew.unique <- unique(skew); skew.ind <- findInterval(skew.unique, s)
  rows.by.grp <- split(seq_along(skew), match(skew, skew.unique))
  if (is.matrix(x)) { res <- matrix(0.0, nrow(x), ncol(x))
    for (g in names(rows.by.grp)) { rows <- rows.by.grp[[g]]; res[rows, ] <- fun.splines[[skew.ind[as.integer(g)]]](x[rows, , drop = FALSE]) }
  } else { res <- numeric(length(x))
    for (g in names(rows.by.grp)) { rows <- rows.by.grp[[g]]; res[rows] <- fun.splines[[skew.ind[as.integer(g)]]](x[rows], deriv = deriv) } }
  res
}
ps_orig <- e$inla.posterior.sample
e$inla.posterior.sample <- function(...) ps_orig(..., seed = 123L)
for (ns in c(1000L, 10000L, 30000L)) {
  set.seed(1); t1 <- system.time(a <- e$inla.rjmarginal(ns, r))[["elapsed"]]
  sh2 <- sh; sh2$speed.fsn <- new_fsn; assign("sn.cache", sh2, envir = env)
  set.seed(1); t2 <- system.time(b <- e$inla.rjmarginal(ns, r))[["elapsed"]]
  assign("sn.cache", sh, envir = env)
  cat(sprintf("rjmarginal(%d), 60 nodes: old %.2f s new %.2f s identical=%s\n", ns, t1, t2, identical(a, b)))
}
