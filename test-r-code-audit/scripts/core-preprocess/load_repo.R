suppressPackageStartupMessages(library(INLA))
inla.setOption(num.threads = "2:1")
repo_r <- "/Users/haziqj/GitHub/r-inla/.claude/worktrees/r-inla-speed-audit-42a1c5/rinla/R"
load_repo <- function(compile = TRUE) {
  e <- new.env(parent = asNamespace("INLA"))
  files <- list.files(repo_r, pattern = "[.]R$", full.names = TRUE)
  bad <- character()
  for (f in files) {
    ok <- tryCatch({sys.source(f, envir = e, keep.source = FALSE); TRUE}, error = function(err) {bad <<- c(bad, paste(basename(f), conditionMessage(err))); FALSE})
  }
  if (length(bad)) message("failed: ", paste(bad, collapse = "; "))
  if (compile) {
    for (nm in ls(e, all.names = TRUE)) {
      fn <- get(nm, envir = e)
      if (is.function(fn) && !is.primitive(fn)) {
        assign(nm, compiler::cmpfun(fn), envir = e)
      }
    }
  }
  e
}
