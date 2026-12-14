## Scaling of the recurrent-event (subject) coxph expansion: inla.expand.dataframe.2
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/antipattern-sweep/load_repo.R")
e <- compile_env(load_repo())
set.seed(1)
for (ns in c(1000, 2000, 4000)) {
  subject <- rep(seq_len(ns), times = 3)
  time <- rexp(3 * ns); event <- rbinom(3 * ns, 1, 0.7)
  d <- data.frame(x = rep(rnorm(ns), times = 3), z = rep(rnorm(ns), times = 3))  # 1-column data.frame crashes (drop bug)
  y <- inla.surv(time, event, subject = subject)
  t <- system.time(r <- e$inla.expand.dataframe.2(y, d, control.hazard = list(n.intervals = 15, cutpoints = NULL)))[["elapsed"]]
  cat(sprintf("subjects=%d rows=%d: %.2f s\n", ns, 3 * ns, t))
}
