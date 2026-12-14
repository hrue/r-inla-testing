source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/antipattern-sweep/load_repo.R")
e <- compile_env(load_repo())
inla.setOption(num.threads = "2:1")
set.seed(1)
n <- 2e5
d <- data.frame(y = rnorm(n), x1 = rnorm(n), x2 = rnorm(n), x3 = rnorm(n),
                fac = factor(sample(letters[1:10], n, TRUE)),
                id = sample(5000, n, TRUE), t = sample(300, n, TRUE))
d$y[sample(n, 1000)] <- NA
fit <- NULL
Rprof(pf <- tempfile(), interval = 0.005, memory.profiling = FALSE)
fit <- e$inla(y ~ x1 + x2 + x3 + fac + f(id, model = "iid") + f(t, model = "rw2"),
            data = d, control.predictor = list(compute = TRUE),
            control.inla = list(int.strategy = "eb"))
Rprof(NULL)
print(fit$cpu.used)
s <- summaryRprof(pf)
print(head(s$by.self, 25))
print(head(s$by.total, 45))
## Pre-phase only: drop collect
lines <- readLines(pf)
cat("samples:", length(lines), "\n")
pre <- lines[!grepl("inla.collect.results", lines)]
writeLines(pre, pf2 <- tempfile())
s2 <- summaryRprof(pf2)
print(head(s2$by.total, 60))
