source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/antipattern-sweep/load_repo.R")
e <- compile_env(load_repo())
p <- new.env(parent = e)
## extract auditor's proposed functions from their script text
s1 <- readLines("/private/tmp/claude-501/s/600391098748/scratchpad/audit/antipattern-sweep/bench_coxph.R")
a <- grep("^p\\$inla.get.poisson.data.1 <- function", s1); b <- grep("^environment\\(p\\$inla.get.poisson.data.1\\)", s1)
eval(parse(text = s1[a:(b - 1)]))
s2 <- readLines("/private/tmp/claude-501/s/600391098748/scratchpad/audit/antipattern-sweep/bench_coxph_subject.R")
a <- grep("^p\\$inla.get.poisson.data.2 <- function", s2); b <- grep("^for \\(nm in ls\\(p\\)\\)", s2)
eval(parse(text = s2[a:(b - 1)]))
for (nm in ls(p)) environment(p[[nm]]) <- p
p <- compile_env(p)
cmp <- function(f, ...) {
  r1 <- tryCatch(e[[f]](...), error = function(err) paste("ERR:", conditionMessage(err)))
  r2 <- tryCatch(p[[f]](...), error = function(err) paste("ERR:", conditionMessage(err)))
  list(ident = identical(r1, r2), r1 = r1, r2 = r2)
}
## ---- poisson.data.1 edge cases ----
set.seed(5)
cp <- seq(0, 10, by = 1)
cases <- list(
  ties = list(time = c(0, 1, 2, 10, 5.5, 3), trunc = c(0, 0, 1, 2, 5, 0), ev = c(1, 0, 1, 1, 0, 1)),
  trunc_eq = list(time = c(2.5, 3.5, 7), trunc = c(2.1, 3.0, 6.9), ev = c(1, 1, 0)),
  len1 = list(time = 4.2, trunc = 0, ev = 1),
  int_time = list(time = c(1L, 5L, 9L), trunc = c(0L, 0L, 0L), ev = c(1L, 0L, 1L)),
  trunc_gt = list(time = c(2, 5), trunc = c(0, 6), ev = c(1, 1)),
  out_of_range = list(time = c(2, 11), trunc = c(0, 0), ev = c(1, 1))
)
for (nm in names(cases)) { cs <- cases[[nm]]; r <- cmp("inla.get.poisson.data.1", cs$time, cs$trunc, cs$ev, cp)
  cat("pd1", nm, "identical:", r$ident, if (!r$ident) paste("|", substr(paste(r$r1), 1, 60)[1], "||", substr(paste(r$r2), 1, 60)[1]), "\n") }
for (n in c(10000, 50000, 200000)) {
  time <- rexp(n); ev <- rbinom(n, 1, .7); tr <- pmin(time * runif(n), time) * rbinom(n, 1, .5); cpt <- seq(0, max(time), length.out = 16)
  t1 <- system.time(x1 <- e$inla.get.poisson.data.1(time, tr, ev, cpt))[[3]]; t2 <- system.time(x2 <- p$inla.get.poisson.data.1(time, tr, ev, cpt))[[3]]
  cat(sprintf("pd1 n=%d old %.3f new %.4f x%.0f identical %s\n", n, t1, t2, t1 / t2, identical(x1, x2)))
}
## ---- expand.dataframe.2 ----
ch <- list(n.intervals = 15, cutpoints = NULL)
mk <- function(ns, reps = 3) {
  subject <- rep(seq_len(ns), times = reps); time <- runif(reps * ns, 0, 10); event <- rbinom(reps * ns, 1, .7)
  d <- data.frame(x = rep(rnorm(ns), times = reps), z = rep(sample(letters, ns, TRUE), times = reps), f = factor(rep(sample(c("a", "b"), ns, TRUE), times = reps)))
  list(y = inla.surv(time, event, subject = subject), d = d)
}
## unequal reps per subject, subject order shuffled
set.seed(9); ns <- 500; subj <- sample(rep(1:ns, times = sample(1:5, ns, TRUE))); nr <- length(subj)
x <- rnorm(ns)[subj]; z <- letters[(1:ns %% 26) + 1][subj]
y <- inla.surv(runif(nr, 0, 10), rbinom(nr, 1, .6), subject = subj)
r <- cmp("inla.expand.dataframe.2", y, data.frame(x = x, z = z), ch); cat("ed2 unequal/shuffled identical:", r$ident, "\n")
## NA covariate constant within subject
xna <- x; xna[subj == 3] <- NA
r <- cmp("inla.expand.dataframe.2", y, data.frame(x = xna, z = z), ch); cat("ed2 NA-constant identical:", r$ident, "\n")
## one-column data frame (pre-existing crash)
r <- cmp("inla.expand.dataframe.2", y, data.frame(x = x), ch); cat("ed2 one-col: old:", if (is.character(r$r1)) r$r1 else "ok", " new:", if (is.character(r$r2)) r$r2 else "ok", "\n")
## tiny numeric differences within subject
x2 <- x; x2[which(subj == 1)[1]] <- x2[which(subj == 1)[1]] * (1 + 1e-15)
r <- cmp("inla.expand.dataframe.2", y, data.frame(x = x2, z = z), ch); cat("ed2 1e-15 diff: old:", if (is.character(r$r1)) r$r1 else "ok", " new:", if (is.character(r$r2)) r$r2 else "ok", "\n")
## data with time/event columns included (as when response built with with(data, ...))
dd <- data.frame(time = y$time, event = y$event, id = subj, x = x)
r <- cmp("inla.expand.dataframe.2", y, dd, ch); cat("ed2 with time col: old:", if (is.character(r$r1)) r$r1 else "ok", " new:", if (is.character(r$r2)) r$r2 else "ok", "\n")
for (ns in c(2000, 8000, 16000)) {
  m <- mk(ns)
  t1 <- system.time(r1 <- e$inla.expand.dataframe.2(m$y, m$d, control.hazard = ch))[[3]]
  t2 <- system.time(r2 <- p$inla.expand.dataframe.2(m$y, m$d, control.hazard = ch))[[3]]
  cat(sprintf("ed2 subjects=%d old %.2f new %.3f x%.0f identical %s\n", ns, t1, t2, t1 / t2, identical(r1, r2)))
}
