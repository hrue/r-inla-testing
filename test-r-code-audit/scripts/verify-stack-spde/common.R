suppressPackageStartupMessages({
  library(INLA)
  library(Matrix)
  library(fmesher)
})
repo <- "/Users/haziqj/GitHub/r-inla/.claude/worktrees/r-inla-speed-audit-42a1c5/rinla/R"
src_env <- function(files) {
  en <- new.env(parent = asNamespace("INLA"))
  for (f in files) sys.source(file.path(repo, f), envir = en)
  en
}
mtime <- function(f, reps = 5) {
  gc(FALSE)
  median(vapply(seq_len(reps), function(i) system.time(f(), gcFirst = FALSE)[[3]], 0))
}
