suppressMessages(library(INLA))
cat("INLA version:", as.character(packageVersion("INLA")), "\n")
ns <- asNamespace("INLA")
src <- "/Users/haziqj/GitHub/r-inla/.claude/worktrees/r-inla-speed-audit-42a1c5/rinla/R"
e <- new.env(parent = ns)
for (f in c("create.data.file.R", "sections.R", "fmesher-io.R", "utils.R", "sm.R", "inla.R", "lincomb.R", "stack.R"))
  sys.source(file.path(src, f), envir = e)
for (nm in ls(e)) {
  if (exists(nm, envir = ns, inherits = FALSE)) {
    a <- get(nm, envir = e); b <- get(nm, envir = ns)
    if (is.function(a) && is.function(b)) {
      same <- identical(deparse(a), deparse(b))
      if (!same) cat("DIFFERS:", nm, "\n")
    }
  } else cat("NOT IN NS:", nm, "\n")
}
