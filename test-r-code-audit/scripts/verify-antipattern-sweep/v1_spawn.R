suppressMessages(library(INLA))
inla.setOption(num.threads = "2:1")
library(microbenchmark)
print(packageVersion("INLA"))
print(body(parallel::detectCores))
print(microbenchmark(
  dc = parallel::detectCores(all.tests = TRUE, logical = FALSE),
  getopt = inla.getOption("num.threads"),
  osmac = INLA:::inla.os("mac"),
  oslinux = INLA:::inla.os("linux"),
  ostype = INLA:::inla.os.type(),
  times = 20), signif = 3)
## Count system calls during a fit
set.seed(1)
n <- 1000
d <- data.frame(y = rnorm(n), x = rnorm(n), id = sample(1:50, n, TRUE), t = sample(1:100, n, TRUE))
d$t[1:100] <- 1:100
fml <- y ~ x + f(id, model = "iid") + f(t, model = "rw2")
r <- inla(fml, data = d)  # warm-up
cnt <- new.env(); cnt$dc <- 0; cnt$sys <- 0; cnt$cmds <- character()
trace(parallel::detectCores, quote(cnt$dc <- cnt$dc + 1), print = FALSE)
trace(base::system, quote({cnt$sys <- cnt$sys + 1; cnt$cmds <- c(cnt$cmds, substr(command, 1, 40))}), print = FALSE)
r <- inla(fml, data = d)
untrace(parallel::detectCores); untrace(base::system)
cat("detectCores calls:", cnt$dc, " system calls:", cnt$sys, "\n")
print(table(cnt$cmds))
print(r$cpu.used)
