## Benchmark: recurrent-event coxph expansion (inla.surv(..., subject = )),
## inla.expand.dataframe.2 + inla.get.poisson.data.2: O(n * subjects) today.
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/antipattern-sweep/load_repo.R")
e <- compile_env(load_repo())
p <- new.env(parent = e)
p$inla.get.poisson.data.2 <- function(subject, time, event, cutpoints) {
    nn <- max(subject)
    K <- length(cutpoints) - 1L
    ds <- diff(cutpoints)
    fs <- factor(subject, levels = 1L:nn)
    rec <- cut(time, cutpoints, labels = 1L:K)  # as in the loop: include.lowest = FALSE
    ris <- tapply(event, list(fs, rec), sum)
    ris[is.na(ris)] <- 0
    dimnames(ris) <- NULL
    tmax <- as.vector(tapply(time, fs, max))
    end <- as.numeric(cut(tmax, cutpoints, include.lowest = TRUE))
    Emat <- matrix(ds, nn, K, byrow = TRUE)
    Emat[col(Emat) > end] <- 0
    Emat[cbind(1L:nn, end)] <- tmax - cutpoints[end]
    index <- rep(1L:nn, each = K)
    baseline.hazard <- rep(1L:K, nn)
    dc <- cbind(index, E = as.vector(t(Emat)), totalevent = as.vector(t(ris)), baseline.hazard)
    data.frame(indicator = dc[, 1L], E = dc[, 2L], y = dc[, 3L], baseline.hazard = dc[, 4L])
}
p$inla.expand.dataframe.2 <- e$inla.expand.dataframe.2
## Replace only the per-subject loop: first row by match(), constancy check by duplicated().
body(p$inla.expand.dataframe.2)[[15]] <- quote({
    subject.first.line <- match(seq_along(jj), subject)
    for (col in dataframe) {
        if (anyDuplicated(subject) && sum(!duplicated(data.frame(s = subject, v = col))) > length(jj)) {
            stop("coxph with subject only works for fixed covariates")
        }
    }
})
for (nm in ls(p)) environment(p[[nm]]) <- p
p <- compile_env(p)
print(body(e$inla.expand.dataframe.2)[[15]][1:2])  # sanity: the replaced statement is the loop

set.seed(1)
res <- data.frame()
for (ns in c(1000, 4000, 16000)) {
  subject <- rep(seq_len(ns), times = 3)
  time <- runif(3 * ns, 0, 10); event <- rbinom(3 * ns, 1, 0.7)
  d <- data.frame(x = rep(rnorm(ns), times = 3), z = rep(sample(letters, ns, TRUE), times = 3))
  y <- inla.surv(time, event, subject = subject)
  ch <- list(n.intervals = 15, cutpoints = NULL)
  t1 <- if (ns <= 16000) system.time(r1 <- e$inla.expand.dataframe.2(y, d, control.hazard = ch))[["elapsed"]] else NA
  t2 <- system.time(r2 <- p$inla.expand.dataframe.2(y, d, control.hazard = ch))[["elapsed"]]
  if (!is.na(t1)) stopifnot(identical(r1, r2))
  res <- rbind(res, data.frame(subjects = ns, rows_in = 3 * ns, rows_out = nrow(r2$data), cur = t1, new = t2, speedup = round(t1 / t2, 1)))
}
print(res)
## varying covariate is still rejected
d2 <- data.frame(x = rnorm(30), z = rnorm(30)); y2 <- inla.surv(runif(30), rbinom(30, 1, .5), subject = rep(1:10, 3))
m1 <- tryCatch(e$inla.expand.dataframe.2(y2, d2, list(n.intervals = 5, cutpoints = NULL)), error = conditionMessage)
m2 <- tryCatch(p$inla.expand.dataframe.2(y2, d2, list(n.intervals = 5, cutpoints = NULL)), error = conditionMessage)
cat("current :", if (is.character(m1)) m1 else "NO ERROR (varying covariates silently accepted)", "\n")
cat("proposed:", if (is.character(m2)) m2 else "NO ERROR", "\n")
d3 <- data.frame(x = rnorm(30), z = rep(1:10, 3)); y3 <- y2  # x varies, z constant
m1 <- tryCatch(e$inla.expand.dataframe.2(y3, d3, list(n.intervals = 5, cutpoints = NULL)), error = conditionMessage)
m2 <- tryCatch(p$inla.expand.dataframe.2(y3, d3, list(n.intervals = 5, cutpoints = NULL)), error = conditionMessage)
stopifnot(identical(m1, m2)); cat("one varying covariate, error identical:", m1, "\n")
