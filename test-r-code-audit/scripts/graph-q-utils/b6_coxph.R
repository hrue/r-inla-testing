## Benchmark: inla.coxph data expansion, current vs proposed vectorised
## inla.get.poisson.data.1/2 and inla.expand.dataframe.1/2
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/graph-q-utils/common.R")
old <- load_repo(c("expand.dataframe.R", "coxph.R"))
new <- load_repo(c("expand.dataframe.R", "coxph.R"))
sys.source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/graph-q-utils/new_coxph.R", envir = new)
st <- function(expr) system.time(expr, gcFirst = FALSE)[["elapsed"]]
args <- commandArgs(TRUE)
skip.old.big <- length(args) > 0 && args[1] == "skipbig"
out <- NULL

## (1) no subject: right-censored + left-truncated data, several hazard settings
for (n in c(1e4, 1e5)) {
  set.seed(2)
  tt <- rexp(n)
  trunc <- ifelse(runif(n) < 0.3, runif(n) * tt, 0)
  dat <- data.frame(time = tt, trunc = trunc, event = rbinom(n, 1, 0.7), x1 = rnorm(n), x2 = rnorm(n),
                    x3 = rnorm(n), g = factor(sample(letters[1:10], n, TRUE)))
  for (nint in c(15, 50)) {
    fo <- inla.surv(time, event, truncation = trunc) ~ x1 + x2 + x3 + g
    ch <- list(n.intervals = nint)
    t0 <- st(r0 <- old$inla.coxph(fo, data = dat, control.hazard = ch))
    t1 <- st(r1 <- new$inla.coxph(fo, data = dat, control.hazard = ch))
    stopifnot(identical(r0, r1))
    out <- rbind(out, data.frame(what = "inla.coxph (no subject, truncation)", n = n,
                                 setting = paste0("n.intervals=", nint), rows = nrow(r0$data),
                                 old = t0, new = t1))
  }
}
## (2) recurrent events with subject (quadratic in the number of subjects)
for (ns in c(2000, 5000, 20000)) {
  set.seed(1)
  nrec <- sample(1:5, ns, TRUE)
  subject <- rep(seq_len(ns), nrec)
  n <- length(subject)
  time <- ave(rexp(n), subject, FUN = cumsum)
  dat <- list(y = inla.surv(time, rbinom(n, 1, 0.8), subject = subject),
              x1 = rnorm(ns)[subject], x2 = rnorm(ns)[subject], g = factor(sample(letters, ns, TRUE))[subject])
  if (ns >= 20000 && skip.old.big) {
    t0 <- NA
    t1 <- st(r1 <- new$inla.coxph(y ~ x1 + x2 + g, data = dat))
  } else {
    t0 <- st(r0 <- old$inla.coxph(y ~ x1 + x2 + g, data = dat))
    t1 <- st(r1 <- new$inla.coxph(y ~ x1 + x2 + g, data = dat))
    stopifnot(identical(r0, r1))
  }
  out <- rbind(out, data.frame(what = "inla.coxph (subject)", n = n, setting = paste0("subjects=", ns),
                               rows = nrow(r1$data), old = t0, new = t1))
}
## (3) the error for time-varying covariates within subject is kept
dat$x3 <- rnorm(length(subject))
e0 <- tryCatch(old$inla.coxph(y ~ x1 + x3, data = dat), error = conditionMessage)
e1 <- tryCatch(new$inla.coxph(y ~ x1 + x3, data = dat), error = conditionMessage)
cat("time-varying covariate error, old:", e0, "\n                             new:", e1, "\n")
out$speedup <- round(out$old / out$new, 1)
print(out, row.names = FALSE)
