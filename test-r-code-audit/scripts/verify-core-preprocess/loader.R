suppressPackageStartupMessages(library(INLA))
inla.setOption(num.threads = "2:1")
repo_r <- "/Users/haziqj/GitHub/r-inla/.claude/worktrees/r-inla-speed-audit-42a1c5/rinla/R"
load_src <- function() {
  e <- new.env(parent = asNamespace("INLA"))
  for (f in list.files(repo_r, pattern = "[.]R$", full.names = TRUE)) {
    tryCatch(sys.source(f, envir = e, keep.source = FALSE),
             error = function(err) message("FAILED ", basename(f), ": ", conditionMessage(err)))
  }
  for (nm in ls(e, all.names = TRUE)) {
    fn <- get(nm, envir = e)
    if (is.function(fn) && !is.primitive(fn)) assign(nm, compiler::cmpfun(fn), envir = e)
  }
  e
}
## count system() calls with a counter
sys_count <- new.env(); sys_count$n <- 0L; sys_count$cmds <- character()
count_system <- function(expr) {
  sys_count$n <- 0L; sys_count$cmds <- character()
  suppressMessages(trace(base::system, tracer = quote({sys_count$n <- sys_count$n + 1L; sys_count$cmds <- c(sys_count$cmds, substr(command, 1, 50))}), print = FALSE, where = baseenv()))
  on.exit(suppressMessages(untrace(base::system, where = baseenv())))
  force(expr)
  list(n = sys_count$n, cmds = table(sys_count$cmds))
}
