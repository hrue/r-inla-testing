## Benchmark: per-call process spawns in option/OS helpers.
##   inla.getOption.default() -> parallel::detectCores() -> system("sysctl ...")
##   inla.os("mac"/"linux")   -> system("sw_vers -productVersion") on macOS
## Patched into the in-memory INLA namespace of this R process only.
suppressMessages(library(INLA)); library(microbenchmark)
inla.setOption(num.threads = "2:1")
set.seed(1); n <- 1000
d <- data.frame(y = rnorm(n), x = rnorm(n), id = sample(50, n, TRUE), t = sample(100, n, TRUE))
fo <- y ~ x + f(id, model = "iid") + f(t, model = "rw2")
K <- 15
invisible(inla(fo, data = d))
mb <- function(expr) summary(microbenchmark(list = list(x = substitute(expr)), times = 50), unit = "ms")$median
os_cur <- c(mac = mb(INLA:::inla.os("mac")), linux = mb(INLA:::inla.os("linux")), type = mb(INLA:::inla.os.type()))
go_cur <- mb(INLA::inla.getOption("num.threads"))
t_cur <- system.time(for (k in 1:K) f1 <- inla(fo, data = d))[["elapsed"]] / K
pre_cur <- mean(replicate(K, inla(fo, data = d)$cpu.used[["Pre"]]))
qi <- Matrix::Diagonal(10, 2)
q_cur <- system.time(for (k in 1:10) inla.qinv(qi))[["elapsed"]] / 10

## ----- Patch 1: cache the defaults ------------------------------------------
old_default <- INLA:::inla.getOption.default
new_default <- local({ cache <- NULL; function() { if (is.null(cache)) cache <<- old_default(); cache } })
stopifnot(identical(new_default(), old_default()))
assignInNamespace("inla.getOption.default", new_default, "INLA")
t_p1 <- system.time(for (k in 1:K) f2 <- inla(fo, data = d))[["elapsed"]] / K

## ----- Patch 2: memoise inla.os() per type ---------------------------------
old_os <- INLA:::inla.os
new_os <- local({
  cache <- list()
  function(type = c("linux", "mac", "mac.arm64", "windows", "else")) {
    if (missing(type)) stop("Type of OS is required.")
    type <- match.arg(type)
    if (is.null(cache[[type]])) cache[[type]] <<- old_os(type)  # sw_vers check/warning runs once
    cache[[type]]
  }
})
environment(new_os) <- list2env(list(old_os = old_os, cache = list()), parent = asNamespace("INLA"))
for (ty in c("linux", "mac", "mac.arm64", "windows", "else")) stopifnot(identical(new_os(ty), old_os(ty)))
assignInNamespace("inla.os", new_os, "INLA")
os_new <- c(mac = mb(INLA:::inla.os("mac")), linux = mb(INLA:::inla.os("linux")), type = mb(INLA:::inla.os.type()))
go_new <- mb(INLA::inla.getOption("num.threads"))
t_p2 <- system.time(for (k in 1:K) f3 <- inla(fo, data = d))[["elapsed"]] / K
pre_p2 <- mean(replicate(K, inla(fo, data = d)$cpu.used[["Pre"]]))
q_new <- system.time(for (k in 1:10) inla.qinv(qi))[["elapsed"]] / 10
stopifnot(isTRUE(all.equal(f1$summary.fixed, f3$summary.fixed, tolerance = 1e-4)))
cat("median ms per call, current vs cached:\n"); print(rbind(current = c(os_cur, getOption = go_cur), cached = c(os_new, getOption = go_new)))
cat(sprintf("small inla() fit wall: current %.3f s | +cached defaults %.3f s | +memoised inla.os %.3f s  (total x%.2f, saves %.0f ms/fit)\n",
            t_cur, t_p1, t_p2, t_cur / t_p2, 1000 * (t_cur - t_p2)))
cat(sprintf("Pre phase: current %.3f s, both patches %.3f s (x%.2f)\n", pre_cur, pre_p2, pre_cur / pre_p2))
cat(sprintf("inla.qinv(10x10) wall: current %.3f s, patched %.3f s (x%.2f)\n", q_cur, q_new, q_cur / q_new))
