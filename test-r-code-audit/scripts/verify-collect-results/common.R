## Shared helpers for the verification scripts
suppressPackageStartupMessages({
  library(INLA)
  library(Matrix)
})
repo <- "/Users/haziqj/GitHub/r-inla/.claude/worktrees/r-inla-speed-audit-42a1c5/rinla/R"
vdir <- "/private/tmp/claude-501/s/600391098748/scratchpad/audit/verify-collect-results"
rdA <- file.path(vdir, "fitA/inla.model/results.files-0000000000")
rdB <- file.path(vdir, "fitB/inla.model/results.files-0000000000")

## Repository source in an env whose parent is the INLA namespace, byte-compiled
load_repo <- function(compile = TRUE) {
  e <- new.env(parent = asNamespace("INLA"))
  for (f in c("utils.R", "binary.R", "fmesher-io.R", "collect.results.R")) {
    sys.source(file.path(repo, f), envir = e)
  }
  if (compile) {
    for (nm in ls(e, all.names = TRUE)) {
      f <- get(nm, envir = e)
      if (is.function(f)) assign(nm, compiler::cmpfun(f), envir = e)
    }
  }
  e
}
## Swap a function into env e (keeps e as its enclosure) and byte-compile it
swap <- function(e, name, f) {
  environment(f) <- e
  assign(name, compiler::cmpfun(f), envir = e)
  invisible(e)
}
## Median elapsed over reps
med <- function(expr, reps = 5L) {
  expr <- substitute(expr)
  env <- parent.frame()
  invisible(eval(expr, env))
  ts <- vapply(seq_len(reps), function(r) system.time(eval(expr, env), gcFirst = TRUE)[[3]], 0)
  median(ts)
}
## Peak vector heap (MB) of one evaluation, from gc() max used
peak <- function(expr) {
  expr <- substitute(expr)
  env <- parent.frame()
  gc()
  g0 <- gc(reset = TRUE)
  res <- eval(expr, env)
  g1 <- gc()
  rm(res)
  g1[2, ncol(g1)] - g0[2, 2]
}
