## Create a realistic inla results directory (kept on disk) for benchmarking
suppressPackageStartupMessages(library(INLA))
inla.setOption(num.threads = "2:1")
set.seed(1)
out <- "/private/tmp/claude-501/s/600391098748/scratchpad/audit/collect-results/run1"
unlink(out, recursive = TRUE)
n <- as.integer(commandArgs(TRUE)[1])
if (is.na(n)) n <- 1e5
x1 <- rnorm(n); x2 <- rnorm(n); x3 <- rnorm(n)
fac <- factor(sample(letters[1:10], n, TRUE))
id <- sample(1:5000, n, TRUE)
t <- sample(1:300, n, TRUE)
y <- 1 + x1 - x2 + 0.5 * x3 + rnorm(5000)[id] + sin(t / 30) + rnorm(n)
d <- data.frame(y, x1, x2, x3, fac, id, t)
tt <- system.time(
r <- inla(y ~ x1 + x2 + x3 + fac + f(id, model = "iid") + f(t, model = "rw2", scale.model = TRUE),
          data = d,
          control.predictor = list(compute = TRUE),
          control.compute = list(config = TRUE, dic = TRUE, waic = TRUE, cpo = TRUE,
                                 return.marginals.predictor = TRUE),
          keep = TRUE, working.directory = out)
)
print(tt)
print(r$cpu.used)
saveRDS(r$cpu.used, file.path(dirname(out), "run1_cpu.rds"))
