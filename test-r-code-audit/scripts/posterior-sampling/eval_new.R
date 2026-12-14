################################################################################
#
# Proposed faster inla.posterior.sample.eval(). Same output as the repository
# version. Changes:
#   1. the user function is byte-compiled once, against the environment of
#      the first sample, instead of being JIT-compiled again for every sample
#      (environment<- makes a fresh closure copy each time, so the JIT result
#      was never reused).
#   2. latent pieces are extracted by vector indexing, which skips building
#      and then dropping a names vector for every tag of every sample.
# Must be sys.source()d into an environment whose parent is
# asNamespace("INLA").
#
################################################################################

`inla.posterior.sample.eval` <- function(fun, samples, return.matrix = TRUE, ...) {
    contents <- attr(samples, which = ".contents", exact = TRUE)
    if (is.null(contents)) {
        stop("Argument 'samples' must be the output from 'inla.posterior.sample()'.")
    }

    if (is.character(fun)) {
        arg <- NULL
        for(nm in fun) {
            arg <- paste0(if (is.null(arg)) "" else paste0(arg, ","), "get('", nm, "')")
        }
        fun <- inla.eval(paste0("function(...) return(c(", arg, "))"))
    } else {
        fun <- match.fun(fun)
    }

    ## index vectors for each tag, built once
    tag.idx <- lapply(seq_along(contents$tag), function(i) {
        contents$start[i]:(contents$start[i] + contents$length[i] - 1)
    })

    make.env <- function(a.sample, .contents) {
        env <- new.env()
        assign("theta", as.vector(a.sample$hyperpar), envir = env)
        if (!is.null(.contents$A)) {
            assign("A", .contents$A, envir = env)
        }
        if (!is.null(.contents$pA)) {
            assign("pA", .contents$pA, envir = env)
        }
        lat <- a.sample$latent
        for (i in seq_along(.contents$tag)) {
            assign(.contents$tag[i], as.vector(lat[tag.idx[[i]]]), envir = env)
        }
        if (exists("(Intercept)", envir = env)) {
            assign("Intercept", get("(Intercept)", envir = env), envir = env)
        }
        parent.env(env) <- .GlobalEnv
        return(env)
    }

    ## compile once, as the JIT would do on the first call
    if (length(samples) > 0L && typeof(fun) == "closure" &&
        typeof(body(fun)) != "bytecode" && compiler::enableJIT(-1L) > 0L) {
        env1 <- make.env(samples[[1L]], contents)
        environment(fun) <- env1
        fun <- compiler::cmpfun(fun)
    }

    my.fun <- function(a.sample, .contents, .fun, ...) {
        environment(.fun) <- make.env(a.sample, .contents)
        return(.fun(...))
    }

    ret <- inla.mclapply(samples, my.fun, .fun = fun, .contents = contents, ...)
    if (return.matrix) {
        ns <- length(ret)
        nm <- names(ret[[1]])
        ret <- matrix(unlist(ret), ncol = ns)
        colnames(ret) <- paste0("sample:", 1:ns)
        rownames(ret) <- if (!is.null(nm)) nm else paste0("fun[", seq_len(nrow(ret)), "]")
    }
    return(ret)
}
