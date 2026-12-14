suppressMessages({library(INLA); library(Matrix)})
inla.setOption(num.threads = "2:1")
src <- "/Users/haziqj/GitHub/r-inla/.claude/worktrees/r-inla-speed-audit-42a1c5/rinla/R"
load_repo <- function(files = c("create.data.file.R", "sections.R", "fmesher-io.R", "utils.R", "sm.R", "inla.call.R", "inla.R")) {
  e <- new.env(parent = asNamespace("INLA"))
  for (f in files) sys.source(file.path(src, f), envir = e)
  e
}
wd_root <- "/private/tmp/claude-501/s/600391098748/scratchpad/audit/write-input/wd"
dir.create(wd_root, showWarnings = FALSE)
fresh_wd <- function() { d <- tempfile("m", tmpdir = wd_root); d }
prof_summary <- function(expr_fun, file = tempfile(fileext = ".out"), interval = 0.005, top = 25) {
  Rprof(file, interval = interval, line.profiling = FALSE, memory.profiling = FALSE)
  t <- system.time(res <- expr_fun())
  Rprof(NULL)
  s <- summaryRprof(file)
  print(t)
  cat("--- by.total ---\n"); print(head(s$by.total, top))
  cat("--- by.self ---\n"); print(head(s$by.self, top))
  invisible(res)
}
load_repo <- function(files = c("create.data.file.R", "sections.R", "fmesher-io.R", "utils.R", "sm.R", "inla.call.R", "inla.R"), compile = TRUE) {
  e <- new.env(parent = asNamespace("INLA"))
  for (f in files) sys.source(file.path(src, f), envir = e)
  if (compile) for (nm in ls(e, all.names = TRUE)) if (is.function(e[[nm]])) {
    fo <- formals(e[[nm]])
    e[[nm]] <- compiler::cmpfun(e[[nm]])
  }
  e
}
