## ----- Configuration ----------------------------------------------------------
suppressPackageStartupMessages(library(INLA))
inla.setOption(num.threads = "2:1")
ns <- asNamespace("INLA")
print(body(get("inla.getOption.default", ns))[[2]])

## cost of detectCores
print(system.time(for (i in 1:20) parallel::detectCores(all.tests = TRUE, logical = FALSE)) / 20)

set.seed(1)
n <- 1000
d <- data.frame(y = rnorm(n), x = rnorm(n), g = sample(1:50, n, TRUE))
invisible(inla(y ~ x + f(g, model = "iid"), data = d))

## count calls
cnt <- new.env(); cnt$n <- 0L; cnt$dc <- 0L
trace("inla.getOption.default", tracer = quote(cnt$n <- cnt$n + 1L), where = ns, print = FALSE)
invisible(inla(y ~ x + f(g, model = "iid"), data = d))
cat("getOption.default calls per inla():", cnt$n, "\n")
untrace("inla.getOption.default", where = ns)

## also count detectCores calls overall using trace on parallel
cnt2 <- new.env(); cnt2$n <- 0L
trace(parallel::detectCores, tracer = quote(cnt2$n <- cnt2$n + 1L), print = FALSE)
invisible(inla(y ~ x + f(g, model = "iid"), data = d))
cat("detectCores calls per inla():", cnt2$n, "\n")
untrace(parallel::detectCores)

time_inla <- function(k = 7) {
  tt <- replicate(k, {
    t0 <- proc.time()[[3]]
    r <- inla(y ~ x + f(g, model = "iid"), data = d)
    c(elapsed = proc.time()[[3]] - t0, pre = r$cpu.used[["Pre"]], run = r$cpu.used[["Running"]], post = r$cpu.used[["Post"]])
  })
  apply(tt, 1, median)
}
opt_before <- inla.getOption()
before <- time_inla()
mb_before <- summary(microbenchmark::microbenchmark(go = inla.getOption("keep"), times = 30), unit = "ms")

## patch: memoised version (exact proposed code)
orig <- get("inla.getOption.default", ns)
fast <- orig
b <- body(orig)
b[[2]] <- quote({
  envir <- inla.get.inlaEnv()
  nt <- get0("default.num.threads", envir = envir, inherits = FALSE)
  if (is.null(nt)) {
    nt <- max(1, min(16, parallel::detectCores(all.tests = TRUE, logical = FALSE)))
    assign("default.num.threads", nt, envir = envir)
  }
})
body(fast) <- b
environment(fast) <- ns
unlockBinding("inla.getOption.default", ns)
assign("inla.getOption.default", fast, envir = ns)
opt_after <- inla.getOption()
cat("identical options:", identical(opt_before, opt_after), "\n")
after <- time_inla()
mb_after <- summary(microbenchmark::microbenchmark(go = inla.getOption("keep"), times = 30), unit = "ms")
print(rbind(before, after))
print(rbind(mb_before[, c("min", "median")], mb_after[, c("min", "median")]))
## restore
assign("inla.getOption.default", orig, envir = ns)
before2 <- time_inla()
print(before2)
