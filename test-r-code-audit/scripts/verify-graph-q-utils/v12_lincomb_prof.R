## Extra: where the R-side time goes in inla() with 1e4 lincombs
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/verify-graph-q-utils/common.R")
set.seed(1)
m <- 2000
nlc <- 10000
dat <- data.frame(y = rnorm(m), idx = seq_len(m))
M <- sparseMatrix(i = rep(seq_len(nlc), each = 10), j = sample.int(m, 10 * nlc, TRUE),
                  x = rnorm(10 * nlc), dims = c(nlc, m))
lc <- inla.make.lincombs(idx = M)
Rprof("v12.prof", interval = 0.01)
t <- el(r <- inla(y ~ 1 + f(idx, model = "iid"), data = dat, lincomb = lc,
                  control.inla = list(int.strategy = "eb")))
Rprof(NULL)
cat("elapsed", t, "\n")
s <- summaryRprof("v12.prof")
print(head(s$by.total[, c("total.time", "self.time")], 25))
print(head(s$by.self[, c("self.time", "total.time")], 10))
