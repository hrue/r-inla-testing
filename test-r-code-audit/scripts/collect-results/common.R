suppressPackageStartupMessages({library(INLA); library(Matrix)})
repo <- "/Users/haziqj/GitHub/r-inla/.claude/worktrees/r-inla-speed-audit-42a1c5/rinla/R"
scratch <- "/private/tmp/claude-501/s/600391098748/scratchpad/audit/collect-results"
rd <- file.path(scratch, "run1/inla.model/results.files-0000000000")
load_repo <- function() {
  e <- new.env(parent = asNamespace("INLA"))
  for (f in c("utils.R", "binary.R", "fmesher-io.R", "collect.results.R"))
    sys.source(file.path(repo, f), envir = e)
  e
}
## timing helper: median elapsed seconds over reps, plus peak vector-heap MB of one call
tm <- function(expr, reps = 5L) {
  expr <- substitute(expr); env <- parent.frame()
  invisible(eval(expr, env))
  ts <- numeric(reps)
  for (r in seq_len(reps)) ts[r] <- system.time(eval(expr, env), gcFirst = TRUE)[3]
  g0 <- gc(reset = TRUE); base <- g0[2, 2]
  res <- eval(expr, env)
  g <- gc()
  rm(res)
  c(sec = median(ts), peakMB = g[2, 7] - base)
}
fmt <- function(label, old, new) {
  cat(sprintf("%-28s old %8.4f s (peak +%6.0f MB) | new %8.4f s (peak +%6.0f MB) | speed-up %5.1fx\n",
              label, old[1], old[2], new[1], new[2], old[1] / new[1]))
}
load_new <- function() {
  e <- new.env(parent = asNamespace("INLA"))
  for (f in c("utils.R", "binary.R", "fmesher-io.R")) sys.source(file.path(repo, f), envir = e)
  sys.source(file.path(scratch, "collect.results.patched.R"), envir = e)
  sys.source(file.path(scratch, "proposed.R"), envir = e)
  e
}
## identical() except for closures (theta.from/to get fresh environments)
same_result <- function(a, b) {
  for (nm in c("to.theta", "from.theta")) {
    stopifnot(identical(lapply(a$misc[[nm]], deparse), lapply(b$misc[[nm]], deparse)))
    a$misc[[nm]] <- b$misc[[nm]] <- NULL
  }
  identical(a, b)
}
compile_env <- function(e) {
  for (nm in ls(e, all.names = TRUE)) {
    f <- get(nm, envir = e)
    if (is.function(f)) assign(nm, compiler::cmpfun(f), envir = e)
  }
  e
}
load_repo_c <- function() compile_env(load_repo())
load_new_c <- function() compile_env(load_new())
## repo code with only the given proposed functions swapped in
load_partial_c <- function(fns, patched = FALSE) {
  e <- new.env(parent = asNamespace("INLA"))
  for (f in c("utils.R", "binary.R", "fmesher-io.R")) sys.source(file.path(repo, f), envir = e)
  sys.source(if (patched) file.path(scratch, "collect.results.patched.R") else file.path(repo, "collect.results.R"), envir = e)
  pe <- new.env(); sys.source(file.path(scratch, "proposed.R"), envir = pe)
  for (fn in fns) { f <- get(fn, pe); environment(f) <- e; assign(fn, f, envir = e) }
  compile_env(e)
}
