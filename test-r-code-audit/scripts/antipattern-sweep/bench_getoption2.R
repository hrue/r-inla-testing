## Benchmark: inla.getOption() spawns a process on every call because
## inla.getOption.default() calls parallel::detectCores() each time.
## Uses the installed INLA (matching binary); the cached default is patched into
## the in-memory namespace of this R process only.
suppressMessages(library(INLA)); library(microbenchmark)
inla.setOption(num.threads = "2:1")
set.seed(1); n <- 1000
d <- data.frame(y = rnorm(n), x = rnorm(n), id = sample(50, n, TRUE), t = sample(100, n, TRUE))
fo <- y ~ x + f(id, model = "iid") + f(t, model = "rw2")
K <- 15
invisible(inla(fo, data = d))
cnt <- 0L
trace("inla.getOption", quote(cnt <<- cnt + 1L), where = asNamespace("INLA"), print = FALSE)
invisible(inla(fo, data = d)); calls_per_fit <- cnt
untrace("inla.getOption", where = asNamespace("INLA"))
old_default <- INLA:::inla.getOption.default
mb1 <- summary(microbenchmark(INLA::inla.getOption("num.threads"), times = 100), unit = "ms")$median
t_cur <- system.time(for (k in 1:K) f1 <- inla(fo, data = d))[["elapsed"]] / K
pre_cur <- mean(replicate(K, inla(fo, data = d)$cpu.used[["Pre"]]))

new_default <- local({
  cache <- NULL
  function() {
    if (is.null(cache)) cache <<- old_default()  # detectCores() runs once per session
    cache
  }
})
stopifnot(identical(new_default(), old_default()))
assignInNamespace("inla.getOption.default", new_default, "INLA")
mb2 <- summary(microbenchmark(INLA::inla.getOption("num.threads"), times = 100), unit = "ms")$median
t_new <- system.time(for (k in 1:K) f2 <- inla(fo, data = d))[["elapsed"]] / K
pre_new <- mean(replicate(K, inla(fo, data = d)$cpu.used[["Pre"]]))
stopifnot(isTRUE(all.equal(f1$summary.fixed, f2$summary.fixed, tolerance = 1e-4)))
cat(sprintf("inla.getOption('num.threads') median: current %.3f ms, cached %.4f ms (x%.0f)\n", mb1, mb2, mb1 / mb2))
cat(sprintf("inla.getOption() calls per small inla() fit: %d\n", calls_per_fit))
cat(sprintf("small inla() fit, wall per fit: current %.3f s, cached %.3f s (x%.2f, saves %.0f ms/fit)\n", t_cur, t_new, t_cur / t_new, 1000 * (t_cur - t_new)))
cat(sprintf("Pre phase: current %.3f s, cached %.3f s (x%.2f)\n", pre_cur, pre_new, pre_cur / pre_new))
