source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/antipattern-sweep/load_repo.R")
inla.setOption(num.threads = "2:1")
ns <- asNamespace("INLA")
## proposed writer from my verification script
src <- readLines("v34_lincomb.R")
s <- grep("^p\\$inla.lincomb.section <- function", src); en <- grep("^p\\$inla.lincomb.section <- compiler", src)
p <- new.env(parent = ns)
eval(parse(text = src[s:en]))
set.seed(1)
n <- 2000; m <- 500
d <- data.frame(y = rnorm(n), x = rnorm(n), idx = sample(1:m, n, TRUE))
d$idx[1:m] <- 1:m
nlc <- 5000
A <- sparseMatrix(i = rep(1:nlc, each = 3), j = sample(m, 3 * nlc, TRUE), x = runif(3 * nlc), dims = c(nlc, m))
t_mk <- system.time(lc <- inla.make.lincombs(idx = A, "(Intercept)" = rep(1, nlc)))[[3]]
cat("make.lincombs (installed) 5000 rows:", t_mk, "\n")
fml <- y ~ x + f(idx, model = "iid")
old <- ns$inla.lincomb.section
for (mode in c("old", "new")) {
  unlockBinding("inla.lincomb.section", ns)
  assign("inla.lincomb.section", if (mode == "old") old else p$inla.lincomb.section, envir = ns)
  lockBinding("inla.lincomb.section", ns)
  t0 <- proc.time()[[3]]
  r <- inla(fml, data = d, lincomb = lc)
  cat(mode, "wall", proc.time()[[3]] - t0, "\n"); print(round(r$cpu.used, 2))
  if (mode == "old") s_old <- r$summary.lincomb.derived else print(all.equal(s_old, r$summary.lincomb.derived, tolerance = 1e-4))
}
