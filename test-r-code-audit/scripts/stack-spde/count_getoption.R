suppressMessages(library(INLA))
inla.setOption(num.threads = "2:1")
cnt <- new.env(); cnt$n <- 0; cnt$dc <- 0
trace("inla.getOption", quote(cnt$n <- cnt$n + 1), where = asNamespace("INLA"), print = FALSE)
trace("detectCores", quote(cnt$dc <- cnt$dc + 1), where = asNamespace("parallel"), print = FALSE)
set.seed(1); n <- 1000; d <- data.frame(y = rnorm(n), x = rnorm(n), g = sample(1:50, n, TRUE))
t <- system.time(r <- inla(y ~ x + f(g, model = "iid"), data = d))[3]
cat("inla() elapsed", t, "s; inla.getOption calls:", cnt$n, "; detectCores calls:", cnt$dc, "\n")
untrace("detectCores", where = asNamespace("parallel"))
cat("detectCores(all.tests=TRUE, logical=FALSE) per call ms:", 1000 * system.time(for (i in 1:200) parallel::detectCores(all.tests = TRUE, logical = FALSE))[3] / 200, "\n")
cat("r$cpu.used:\n"); print(r$cpu.used)
