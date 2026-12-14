## Verify finding 2: coxph data expansion, repo vs proposed (auditor's new_coxph.R)
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/verify-graph-q-utils/common.R")
old <- load_repo(c("expand.dataframe.R", "coxph.R"))
new <- load_repo(c("expand.dataframe.R", "coxph.R"), extra = file.path(aud, "new_coxph.R"))
args <- commandArgs(TRUE)
what <- if (length(args)) args[1] else "edge"

chk <- function(label, expr_old, expr_new) {
  r0 <- tryCatch(expr_old, error = function(e) paste("ERROR:", conditionMessage(e)))
  r1 <- tryCatch(expr_new, error = function(e) paste("ERROR:", conditionMessage(e)))
  cat(sprintf("%-55s identical=%s", label, identical(r0, r1)))
  if (!identical(r0, r1)) {
    if (is.character(r0) && length(r0) == 1) cat("  old:", substr(r0, 1, 70))
    if (is.character(r1) && length(r1) == 1) cat("  new:", substr(r1, 1, 70))
    if (is.list(r0) && is.list(r1)) cat("  all.equal:", isTRUE(all.equal(r0, r1)))
  }
  cat("\n")
}

if (what == "edge") {
  set.seed(5)
  n <- 300
  ## integer times with ties, times hitting cutpoints exactly, user cutpoints
  tt <- sample(1:20, n, TRUE)
  ev <- rbinom(n, 1, 0.6)
  df <- data.frame(tt = tt, ev = ev, x = rnorm(n), s = sample(c("a", "b"), n, TRUE),
                   f = factor(sample(c("u", "v", "w"), n, TRUE), levels = c("w", "v", "u")),
                   xi = sample(1:5, n, TRUE), xna = ifelse(runif(n) < 0.1, NA, rnorm(n)),
                   stringsAsFactors = FALSE)
  fo <- inla.surv(tt, ev) ~ x + s + f + xi + xna
  chk("int times, default cutpoints", old$inla.coxph(fo, df), new$inla.coxph(fo, df))
  chk("int times, user cutpoints 0:20", old$inla.coxph(fo, df, control.hazard = list(cutpoints = 0:20)),
      new$inla.coxph(fo, df, control.hazard = list(cutpoints = 0:20)))
  chk("n.intervals = 1", old$inla.coxph(fo, df, control.hazard = list(n.intervals = 1)),
      new$inla.coxph(fo, df, control.hazard = list(n.intervals = 1)))
  ## truncation including values on cutpoints and equal to time
  df$tr <- pmin(df$tt, sample(c(0, 0, 0, 2, 5, 7.5), n, TRUE))
  fo2 <- inla.surv(tt, ev, truncation = tr) ~ x + f
  chk("truncation on cutpoints/equal time", old$inla.coxph(fo2, df, control.hazard = list(cutpoints = 0:20)),
      new$inla.coxph(fo2, df, control.hazard = list(cutpoints = 0:20)))
  chk("truncation default cutpoints", old$inla.coxph(fo2, df), new$inla.coxph(fo2, df))
  ## single subject
  d1 <- df[1, ]
  chk("n = 1", old$inla.coxph(inla.surv(tt, ev) ~ x, d1), new$inla.coxph(inla.surv(tt, ev) ~ x, d1))
  ## strata
  chk("strata", old$inla.coxph(fo, df, control.hazard = list(strata.name = "s")),
      new$inla.coxph(fo, df, control.hazard = list(strata.name = "s")))
  ## list data with only the response and one covariate
  dl <- list(y = inla.surv(df$tt, df$ev), x = df$x)
  chk("list data, one covariate", old$inla.coxph(y ~ x, dl), new$inla.coxph(y ~ x, dl))
  ## time outside user cutpoints (old: obscure error)
  chk("time beyond user cutpoints", old$inla.coxph(fo, df, control.hazard = list(cutpoints = 0:10)),
      new$inla.coxph(fo, df, control.hazard = list(cutpoints = 0:10)))
  ## event code 2 (left censored) and 3 (interval) mixed in
  ys <- inla.surv(c(df$tt[1:10], 3, 4), c(df$ev[1:10], 2, 3), time2 = c(rep(NA, 11), 6))
  dl2 <- list(y = ys, x = rnorm(12))
  chk("event codes 2/3", old$inla.coxph(y ~ x, dl2), new$inla.coxph(y ~ x, dl2))

  ## subject variants
  set.seed(9)
  ns <- 200
  nrec <- sample(1:4, ns, TRUE)
  sb <- rep(seq_len(ns), nrec)
  m <- length(sb)
  tm <- ave(rexp(m), sb, FUN = cumsum)
  evs <- rbinom(m, 1, 0.8)
  x1 <- rnorm(ns)[sb]
  g <- factor(sample(letters[1:4], ns, TRUE))[sb]
  dl <- list(y = inla.surv(tm, evs, subject = sb), x1 = x1, g = g)
  chk("subject, numeric + factor", old$inla.coxph(y ~ x1 + g, dl), new$inla.coxph(y ~ x1 + g, dl))
  chk("subject, user cutpoints", old$inla.coxph(y ~ x1 + g, dl, control.hazard = list(cutpoints = seq(0, max(tm) + 1, length.out = 8))),
      new$inla.coxph(y ~ x1 + g, dl, control.hazard = list(cutpoints = seq(0, max(tm) + 1, length.out = 8))))
  dl1 <- list(y = inla.surv(tm, evs, subject = sb), x1 = x1)
  chk("subject, single covariate (old errored)", old$inla.coxph(y ~ x1, dl1), new$inla.coxph(y ~ x1, dl1))
  ## two time-varying covariates with equal distinct counts (old passed silently)
  dl3 <- list(y = inla.surv(tm, evs, subject = sb), x1 = rnorm(m), x2 = rnorm(m))
  chk("subject, 2 time-varying covs (old passed)", old$inla.coxph(y ~ x1 + x2, dl3), new$inla.coxph(y ~ x1 + x2, dl3))
  ## subject ids shuffled (not in order of rows) but still 1..K
  perm <- sample(m)
  dl4 <- list(y = inla.surv(tm[perm], evs[perm], subject = sb[perm]), x1 = x1[perm], g = g[perm])
  chk("subject, rows not ordered by subject", old$inla.coxph(y ~ x1 + g, dl4), new$inla.coxph(y ~ x1 + g, dl4))
  ## NA in a fixed covariate
  x1na <- x1
  x1na[sb == 3] <- NA
  dl5 <- list(y = inla.surv(tm, evs, subject = sb), x1 = x1na, g = g)
  chk("subject, NA in fixed covariate", old$inla.coxph(y ~ x1 + g, dl5), new$inla.coxph(y ~ x1 + g, dl5))
}

if (what == "speed") {
  for (n in c(1e3, 1e4, 1e5)) {
    set.seed(2)
    tt <- rweibull(n, 1.5)
    tr <- ifelse(runif(n) < 0.3, runif(n) * tt, 0)
    dat <- data.frame(tt = tt, ev = rbinom(n, 1, 0.7), tr = tr, x1 = rnorm(n), x2 = rnorm(n),
                      g = factor(sample(letters[1:10], n, TRUE)))
    fo <- inla.surv(tt, ev, truncation = tr) ~ x1 + x2 + g
    t0 <- el(r0 <- old$inla.coxph(fo, dat))
    t1 <- el(r1 <- new$inla.coxph(fo, dat))
    cat(sprintf("no subject n=%6d rows=%7d old %.3f s new %.3f s ratio %.1f identical %s\n",
                n, nrow(r0$data), t0, t1, t0 / t1, identical(r0, r1)))
  }
  for (ns in c(500, 2000, 8000)) {
    set.seed(1)
    nrec <- sample(1:5, ns, TRUE)
    sb <- rep(seq_len(ns), nrec)
    m <- length(sb)
    tm <- ave(rexp(m), sb, FUN = cumsum)
    dl <- list(y = inla.surv(tm, rbinom(m, 1, 0.8), subject = sb), x1 = rnorm(ns)[sb],
               g = factor(sample(letters, ns, TRUE))[sb])
    t0 <- el(r0 <- old$inla.coxph(y ~ x1 + g, dl))
    t1 <- el(r1 <- new$inla.coxph(y ~ x1 + g, dl))
    cat(sprintf("subject ns=%5d rows=%6d old %.3f s new %.3f s ratio %.1f identical %s\n",
                ns, m, t0, t1, t0 / t1, identical(r0, r1)))
  }
}

if (what == "e2e") {
  ## whole inla() coxph fit, share of the expansion (repo expansion code)
  n <- as.numeric(args[2])
  set.seed(2)
  tt <- rweibull(n, 1.5)
  dat <- data.frame(tt = tt, ev = rbinom(n, 1, 0.7), x1 = rnorm(n), x2 = rnorm(n))
  fo <- inla.surv(tt, ev) ~ x1 + x2
  t_exp <- el(old$inla.coxph(fo, dat))
  t_new <- el(new$inla.coxph(fo, dat))
  t_fit <- el(r <- inla(fo, family = "coxph", data = dat, control.inla = list(int.strategy = "eb")))
  cat(sprintf("e2e no subject n=%d: inla() %.2f s, repo expansion %.3f s, proposed %.3f s\n", n, t_fit, t_exp, t_new))
}

if (what == "e2e_subject") {
  ns <- as.numeric(args[2])
  set.seed(1)
  nrec <- sample(1:5, ns, TRUE)
  sb <- rep(seq_len(ns), nrec)
  m <- length(sb)
  tm <- ave(rexp(m), sb, FUN = cumsum)
  dl <- list(y = inla.surv(tm, rbinom(m, 1, 0.8), subject = sb), x1 = rnorm(ns)[sb], x2 = rnorm(ns)[sb])
  t_exp <- el(old$inla.coxph(y ~ x1 + x2, dl))
  t_new <- el(new$inla.coxph(y ~ x1 + x2, dl))
  t_fit <- el(r <- inla(y ~ x1 + x2, family = "coxph", data = dl, control.inla = list(int.strategy = "eb")))
  cat(sprintf("e2e subject ns=%d rows=%d: inla() %.2f s, repo expansion %.3f s, proposed %.3f s\n",
              ns, m, t_fit, t_exp, t_new))
}
