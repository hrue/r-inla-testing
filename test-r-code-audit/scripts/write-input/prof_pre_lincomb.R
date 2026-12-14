source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/write-input/common.R")
e <- load_repo()
args <- commandArgs(TRUE)
nlc <- if (length(args)) as.numeric(args[1]) else 5000
n <- 1e4
set.seed(1)
dat <- data.frame(y = rnorm(n), x1 = rnorm(n), x2 = rnorm(n),
                  id = sample(1000, n, TRUE), t = sample(300, n, TRUE))
form <- y ~ x1 + x2 + f(id, model = "iid") + f(t, model = "rw2")
## typical lincombs: a smooth curve of t at nlc points + x1
tl <- system.time({
  W <- matrix(runif(nlc * 300), nlc, 300)
  W[W < 0.9] <- 0
  lc <- inla.make.lincombs(t = W, x1 = rep(1, nlc))
})
cat("inla.make.lincombs time:", tl[3], "\n")
wd <- fresh_wd()
prof_summary(function() e$inla(form, data = dat, inla.call = "", working.directory = wd, keep = TRUE, lincomb = lc))
unlink(wd, recursive = TRUE)
