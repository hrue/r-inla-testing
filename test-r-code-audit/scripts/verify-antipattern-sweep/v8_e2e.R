suppressMessages(library(INLA)); inla.setOption(num.threads = "2:1")
ns <- asNamespace("INLA")
s1 <- readLines("/private/tmp/claude-501/s/600391098748/scratchpad/audit/antipattern-sweep/bench_coxph.R")
a <- grep("^p\\$inla.get.poisson.data.1 <- function", s1); b <- grep("^environment\\(p\\$inla.get.poisson.data.1\\)", s1)
p <- new.env(); eval(parse(text = s1[a:(b - 1)])); environment(p$inla.get.poisson.data.1) <- ns
old <- ns$inla.get.poisson.data.1
set.seed(1); n <- 30000
d <- data.frame(time = rexp(n), cens = rbinom(n, 1, 0.7), x = rnorm(n))
for (m in c("old", "new", "old", "new")) {
  unlockBinding("inla.get.poisson.data.1", ns); assign("inla.get.poisson.data.1", if (m == "old") old else p$inla.get.poisson.data.1, envir = ns); lockBinding("inla.get.poisson.data.1", ns)
  t0 <- proc.time()[[3]]; r <- inla(inla.surv(time, cens) ~ x, family = "coxph", data = d)
  cat(m, "wall", round(proc.time()[[3]] - t0, 2), " "); print(round(r$cpu.used, 2))
}
