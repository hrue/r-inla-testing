source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/verify-stack-spde/common.R")
eo <- src_env("marginal.R")
en <- src_env("marginal.R")
en$inla.dmarginal <- function(x, marginal, log = FALSE) {
  f <- inla.sfmarginal(inla.smarginal(marginal))
  inside <- x >= f[["range"]][[1L]] & x <= f[["range"]][[2L]]
  d <- rep(if (log) -Inf else 0.0, length(x))
  if (any(inside)) {
    v <- f[["fun"]](x[inside])
    d[inside] <- if (log) v else exp(v)
  }
  d
}
environment(en$inla.dmarginal) <- en
## realistic marginals: a real INLA hyperpar marginal and a 75-point one
set.seed(1)
d <- data.frame(y = rnorm(200), g = sample(1:20, 200, TRUE))
inla.setOption(num.threads = "2:1")
r <- inla(y ~ f(g, model = "iid"), data = d)
mlist <- list(gauss75 = cbind(x = seq(-3, 3, length.out = 75), y = dnorm(seq(-3, 3, length.out = 75))),
              hyper = r$internal.marginals.hyperpar[[1]],
              random = r$marginals.random$g[[1]])
for (nm in names(mlist)) {
  m <- mlist[[nm]]
  o <- eo$inla.tmarginal(function(y) exp(y), m); n <- en$inla.tmarginal(function(y) exp(y), m)
  xs <- c(-10, seq(min(m[, 1]), max(m[, 1]), length.out = 50), 10)
  cat(nm, "rows", nrow(m), "tmarginal identical:", identical(o, n),
      " dmarginal identical:", identical(eo$inla.dmarginal(xs, m), en$inla.dmarginal(xs, m)),
      identical(eo$inla.dmarginal(xs, m, log = TRUE), en$inla.dmarginal(xs, m, log = TRUE)), "\n")
  to <- mtime(function() for (i in 1:100) eo$inla.tmarginal(function(y) exp(y), m), 3) / 100
  tn <- mtime(function() for (i in 1:100) en$inla.tmarginal(function(y) exp(y), m), 3) / 100
  cat(sprintf("  tmarginal per call: old %.2f ms new %.2f ms ratio %.2fx\n", 1e3 * to, 1e3 * tn, to / tn))
}
## user-style call: precision -> sd transform
m <- r$marginals.hyperpar[[1]]
to <- mtime(function() for (i in 1:100) eo$inla.tmarginal(function(x) 1 / sqrt(x), m), 3) / 100
tn <- mtime(function() for (i in 1:100) en$inla.tmarginal(function(x) 1 / sqrt(x), m), 3) / 100
cat(sprintf("prec->sd tmarginal: old %.2f ms new %.2f ms identical=%s\n", 1e3 * to, 1e3 * tn,
            identical(eo$inla.tmarginal(function(x) 1 / sqrt(x), m), en$inla.tmarginal(function(x) 1 / sqrt(x), m))))
## Profile the new version to see what remains
Rprof(tf <- tempfile(), interval = 0.002)
for (i in 1:300) en$inla.tmarginal(function(y) exp(y), mlist$gauss75)
Rprof(NULL); print(head(summaryRprof(tf)$by.total[, 1:2], 14))
## dmarginal edge: NA and zero-length
print(try(eo$inla.dmarginal(c(0, NA), mlist$gauss75), silent = TRUE)); print(try(en$inla.dmarginal(c(0, NA), mlist$gauss75), silent = TRUE))
print(try(eo$inla.dmarginal(numeric(0), mlist$gauss75), silent = TRUE)); print(try(en$inla.dmarginal(numeric(0), mlist$gauss75), silent = TRUE))
