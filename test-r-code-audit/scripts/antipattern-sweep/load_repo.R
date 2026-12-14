## Source all repository R files into an env whose parent is the INLA namespace
suppressMessages(library(INLA))
suppressMessages(library(Matrix))
R_DIR <- "/Users/haziqj/GitHub/r-inla/.claude/worktrees/r-inla-speed-audit-42a1c5/rinla/R/"
load_repo <- function() {
  e <- new.env(parent = asNamespace("INLA"))
  fs <- list.files(R_DIR, pattern = "[.]R$", full.names = TRUE)
  fs <- fs[!basename(fs) %in% c("models_documentation.R", "pc-t.R", "zzz.R")]
  bad <- character()
  for (f in fs) {
    ok <- tryCatch({ sys.source(f, envir = e); TRUE }, error = function(err) { bad <<- c(bad, paste(basename(f), conditionMessage(err))); FALSE })
  }
  if (length(bad)) message("failed: ", paste(bad, collapse = "\n"))
  e
}
compile_env <- function(e) {
  for (nm in ls(e, all.names = TRUE)) {
    f <- get(nm, envir = e)
    if (is.function(f) && !is.primitive(f)) {
      cf <- tryCatch(compiler::cmpfun(f), error = function(err) f)
      assign(nm, cf, envir = e)
    }
  }
  invisible(e)
}
