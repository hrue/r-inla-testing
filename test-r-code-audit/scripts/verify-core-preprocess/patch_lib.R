## Independent re-implementations of the auditor's proposals, for verification
route_f <- function(env, fname) {
  fn <- get("inla.interpret.formula", envir = env)
  txt <- gsub("INLA::f(", paste0(fname, "("), deparse(body(fn)), fixed = TRUE)
  body(fn) <- parse(text = paste(txt, collapse = "\n"))[[1]]
  assign("inla.interpret.formula", compiler::cmpfun(fn), envir = env)
  assign(fname, get("f", envir = env), envir = globalenv())
}
put <- function(e, name, fn) { environment(fn) <- e; assign(name, compiler::cmpfun(fn), envir = e) }
patch_P1 <- function(e) {
  orig <- get("inla.getOption.default", envir = e)
  bd <- body(orig)
  stopifnot(grepl("detectCores", deparse(bd[[2]])[1]))
  bd[[2]] <- quote({
    envir <- inla.get.inlaEnv()
    nt <- get0("inla.default.num.threads.cache", envir = envir, inherits = FALSE)
    if (is.null(nt)) {
      nt <- max(1, min(16, parallel::detectCores(all.tests = TRUE, logical = FALSE)))
      assign("inla.default.num.threads.cache", nt, envir = envir)
    }
  })
  body(orig) <- bd
  put(e, "inla.getOption.default", orig)
}
patch_P2 <- function(e) {
  put(e, "inla.os.uncached", get("inla.os", envir = e))
  put(e, "inla.os", function(type = c("linux", "mac", "mac.arm64", "windows", "else")) {
    if (missing(type)) stop("Type of OS is required.")
    type <- match.arg(type)
    envir <- inla.get.inlaEnv()
    key <- paste0("inla.os.cache.", type)
    val <- get0(key, envir = envir, inherits = FALSE)
    if (is.null(val)) { val <- inla.os.uncached(type); assign(key, val, envir = envir) }
    val
  })
}
clear_caches <- function() {
  envir <- INLA:::inla.get.inlaEnv()
  for (k in grep("cache", ls(envir, all.names = TRUE), value = TRUE)) rm(list = k, envir = envir)
}
patch_P4 <- function(e) {
  put(e, "inla.set.hyper.orig", get("inla.set.hyper", envir = e))
  put(e, "inla.set.hyper", function(model = NULL, section = NULL, hyper = NULL, initial = NULL, fixed = NULL,
                                    prior = NULL, param = NULL, debug = FALSE, hyper.default = NULL) {
    if (!debug && is.null(hyper) && is.null(initial) && is.null(fixed) && is.null(prior) &&
        is.null(param) && is.null(hyper.default) && !is.null(section) &&
        is.character(model) && length(model) == 1L) {
      envir <- inla.get.inlaEnv()
      section <- match.arg(section, names(inla.models()))
      cache <- get0("inla.set.hyper.cache", envir = envir, inherits = FALSE)
      if (is.null(cache) || !identical(attr(cache, "version"), inla.version("version")))
        cache <- structure(list(), version = inla.version("version"))
      key <- paste(section, inla.trim.family(model), sep = "\r")
      val <- cache[[key]]
      if (is.null(val)) {
        val <- list(inla.set.hyper.orig(model = model, section = section))
        cache[[key]] <- val
        assign("inla.set.hyper.cache", cache, envir = envir)
      }
      return(val[[1L]])
    }
    inla.set.hyper.orig(model = model, section = section, hyper = hyper, initial = initial, fixed = fixed,
                        prior = prior, param = param, debug = debug, hyper.default = hyper.default)
  })
}
