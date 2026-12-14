## Benchmark: coxph data expansion (inla.get.poisson.data.1 / inla.expand.dataframe.1)
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/antipattern-sweep/load_repo.R")
e <- compile_env(load_repo())
p <- new.env(parent = e)

## ----- Proposed vectorised inla.get.poisson.data.1 ---------------------------
p$inla.get.poisson.data.1 <- function(time, truncation, event, cutpoints) {
    start <- as.numeric(cut(truncation, cutpoints, include.lowest = FALSE))
    end <- as.numeric(cut(time, cutpoints, include.lowest = TRUE))
    ds <- diff(cutpoints)
    if (anyNA(end)) {
        stop("missing value where TRUE/FALSE needed")  # what the loop version raised
    }
    if (any(!is.na(start) & start > end)) {
        stop("Truncation cannot be greater than time")
    }
    first <- ifelse(is.na(start), 1, start)
    m <- end - first + 1  # rows per subject
    nn <- length(time)
    subj <- rep.int(seq_len(nn), m)
    last <- cumsum(m)  # row index of each subject's last row
    pos <- seq_along(subj) - rep.int(last - m, m)  # 1..m within subject
    bh <- first[subj] + pos - 1
    E <- ds[bh]
    y <- numeric(length(bh))
    ## first row of a truncated subject with start < end
    trunc.first <- which(!is.na(start) & start < end)
    E[last[trunc.first] - m[trunc.first] + 1] <- cutpoints[start[trunc.first] + 1] - truncation[trunc.first]
    ## last row of every subject
    E[last] <- time - cutpoints[end]
    same <- which(!is.na(start) & start == end)
    E[last[same]] <- time[same] - truncation[same]
    y[last] <- event
    data.frame(E = E, y = y, indicator = as.numeric(subj), baseline.hazard = bh)
}
environment(p$inla.get.poisson.data.1) <- p
p <- compile_env(p)
p$inla.coxph <- e$inla.coxph; environment(p$inla.coxph) <- p
p$inla.expand.dataframe.1 <- e$inla.expand.dataframe.1; environment(p$inla.expand.dataframe.1) <- p

set.seed(1)
res <- data.frame()
for (n in c(2000, 10000, 50000)) {
  for (tr in c(FALSE, TRUE)) {
    time <- rexp(n); event <- rbinom(n, 1, 0.7)
    truncation <- if (tr) pmin(time * runif(n), time) * rbinom(n, 1, 0.5) else rep(0, n)
    cutpoints <- seq(0, max(time), length.out = 16)
    t1 <- system.time(a <- e$inla.get.poisson.data.1(time, truncation, event, cutpoints))[["elapsed"]]
    t2 <- system.time(b <- p$inla.get.poisson.data.1(time, truncation, event, cutpoints))[["elapsed"]]
    stopifnot(isTRUE(all.equal(a, b, tolerance = 0)) || identical(a, b))
    ident <- identical(a, b)
    res <- rbind(res, data.frame(n = n, truncation = tr, rows = nrow(a), cur = t1, new = t2, speedup = t1 / t2, identical = ident))
  }
}
print(res)

## ----- Whole inla.coxph() call (expansion dominates) -----------------------
n <- 50000
d <- data.frame(time = rexp(n), cens = rbinom(n, 1, 0.7), x = rnorm(n), z = rnorm(n))
fo <- inla.surv(time, cens) ~ x + z
t1 <- system.time(c1 <- e$inla.coxph(fo, d))[["elapsed"]]
t2 <- system.time(c2 <- p$inla.coxph(fo, d))[["elapsed"]]
cat("inla.coxph n=5e4 (default 15 intervals): current", t1, "s, inla.get.poisson.data.1-only fix", t2, "s\n")
