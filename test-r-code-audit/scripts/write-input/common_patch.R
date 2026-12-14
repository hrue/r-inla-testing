load_repo <- function(files = c("create.data.file.R", "sections.R", "fmesher-io.R", "utils.R", "sm.R", "inla.call.R", "inla.R"), compile = TRUE) {
  e <- new.env(parent = asNamespace("INLA"))
  for (f in files) sys.source(file.path(src, f), envir = e)
  if (compile) for (nm in ls(e, all.names = TRUE)) if (is.function(e[[nm]])) {
    fo <- formals(e[[nm]])
    e[[nm]] <- compiler::cmpfun(e[[nm]])
  }
  e
}
