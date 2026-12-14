################################################################################
#
# Effect of memoising the core count used by inla.getOption.default(). The
# patch is applied in memory to this R session's INLA namespace only.
#
################################################################################

## ----- Configuration ----------------------------------------------------------
source("helpers.R")
inla.setOption(num.threads = "2:1")
ns <- asNamespace("INLA")
e <- new.env(parent = ns)
sys.source(file.path(repo, "inla.call.R"), envir = e)

set.seed(1)
n <- 1000
d <- data.frame(y = rnorm(n), x = rnorm(n), g = sample(1:50, n, TRUE))
time_inla <- function(k = 5) {
  invisible(inla(y ~ x + f(g, model = "iid"), data = d))
  tt <- replicate(k, {
    t0 <- proc.time()[[3]]
    r <- inla(y ~ x + f(g, model = "iid"), data = d)
    c(elapsed = proc.time()[[3]] - t0, pre = r$cpu.used[["Pre"]])
  })
  apply(tt, 1, median)
}
before <- time_inla()
b_path <- mb(binary_path = e$inla.binary.path(check = TRUE), call_no_remote = e$inla.call.no.remote(),
  getOption = inla.getOption("keep"), times = 50)
opt_before <- inla.getOption()

## ----- Proposed: compute the core count once per session ------------------------
new_default <- function() {
  ## not exported. separate from inla.getOption() to avoid infinite recursion.
  ## parallel::detectCores() runs a shell command on Unix-alikes, so the value
  ## is computed once per session and kept in the package environment.
  envir <- inla.get.inlaEnv()
  nt <- get0("default.num.threads", envir = envir, inherits = FALSE)
  if (is.null(nt)) {
    nt <- max(1, min(16, parallel::detectCores(all.tests = TRUE, logical = FALSE)))
    assign("default.num.threads", nt, envir = envir)
  }
  body_list <- body(orig_default)[[3]]
  res <- eval(body(orig_default)[[length(body(orig_default))]][[2]])
  res
}
orig_default <- get("inla.getOption.default", ns)
## Simpler and exact: wrap the original, substituting a memoised detectCores
memo_env <- new.env()
fast_default <- orig_default
body(fast_default) <- do.call(substitute, list(body(orig_default), list(parallel = quote(.memo))))
.memo_dc <- function(all.tests = FALSE, logical = TRUE) {
  key <- paste(all.tests, logical)
  v <- memo_env[[key]]
  if (is.null(v)) {
    v <- parallel::detectCores(all.tests = all.tests, logical = logical)
    memo_env[[key]] <- v
  }
  v
}
## replace parallel::detectCores(...) by .memo_dc(...) in the body
rewrite <- function(x) {
  if (is.call(x)) {
    if (identical(x[[1]], quote(parallel::detectCores))) x[[1]] <- quote(.memo_dc)
    for (i in seq_along(x)) if (!is.null(x[[i]])) x[[i]] <- rewrite(x[[i]])
  }
  x
}
fast_default <- orig_default
body(fast_default) <- rewrite(body(orig_default))
ee <- new.env(parent = ns)
ee$.memo_dc <- .memo_dc
environment(fast_default) <- ee
print(body(fast_default)[[2]])
unlockBinding("inla.getOption.default", ns)
assign("inla.getOption.default", fast_default, envir = ns)

after <- time_inla()
a_path <- mb(binary_path = e$inla.binary.path(check = TRUE), call_no_remote = e$inla.call.no.remote(),
  getOption = inla.getOption("keep"), times = 50)
cat("all options identical after patch:", identical(opt_before, inla.getOption()), "\n")
cat(sprintf("inla() small model: elapsed %.3f -> %.3f s (%.2fx), cpu Pre %.3f -> %.3f s\n",
  before[["elapsed"]], after[["elapsed"]], before[["elapsed"]] / after[["elapsed"]], before[["pre"]], after[["pre"]]))
out <- data.frame(expr = b_path$expr, before_us = b_path$median, after_us = a_path$median)
out$ratio <- round(out$before_us / out$after_us, 1)
print(out, row.names = FALSE)
