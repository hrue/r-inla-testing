## Second inla run: many fixed effects (500-level factor) and many lincombs
suppressPackageStartupMessages(library(INLA))
inla.setOption(num.threads = "2:1")
set.seed(2)
out <- "/private/tmp/claude-501/s/600391098748/scratchpad/audit/collect-results/run2"
unlink(out, recursive = TRUE)
n <- 20000; nl <- 500; nlc <- as.integer(commandArgs(TRUE)[1]); if (is.na(nlc)) nlc <- 20000L
fac <- factor(sample(sprintf("L%03d", 1:nl), n, TRUE))
x <- rnorm(n); id <- sample(sprintf("id%05d", 1:20000), n, TRUE)
y <- rnorm(nl)[fac] + x + rnorm(n)
d <- data.frame(y, x, fac, id)
lc <- inla.make.lincombs(x = rnorm(nlc), "(Intercept)" = rep(1, nlc))
tt <- system.time(
r <- inla(y ~ x + fac + f(id, model = "iid"), data = d, lincomb = lc,
          control.compute = list(config = FALSE),
          keep = TRUE, working.directory = out)
)
print(tt); print(r$cpu.used)
