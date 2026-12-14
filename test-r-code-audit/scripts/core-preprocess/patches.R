## Proposed replacements, to be assigned into the repo environment `e`.
## Each keeps the exact semantics of the original, but caches session-constant
## work or skips work that cannot change the result.

## ----- P1: options.R, inla.getOption.default() ----------------------------
## The default list is session-constant except for the detected core count,
## which spawns a subprocess (sysctl on macOS, sh+grep+wc on Linux) on every
## call. Compute it once and keep it in the INLA environment.
inla.getOption.default.new <- function() {
    envir <- inla.get.inlaEnv()
    nt <- get0("inla.default.num.threads.cache", envir = envir, inherits = FALSE)
    if (is.null(nt)) {
        nt <- max(1, min(16, parallel::detectCores(all.tests = TRUE, logical = FALSE)))
        assign("inla.default.num.threads.cache", nt, envir = envir)
    }
    return(
        list(
            inla.arg = NULL,
            num.threads = paste0(nt, ":1"),
            blas.num.threads = 0,
            smtp = "default",
            safe = TRUE,
            keep = FALSE,
            verbose = FALSE,
            save.memory = FALSE,
            internal.opt = TRUE,
            working.directory = NULL,
            silent = TRUE,
            debug = FALSE,
            show.warning.graph.file = TRUE,
            scale.model.default = FALSE,
            short.summary = FALSE,
            inla.timeout = 0,
            inla.mode = "compact",
            malloc.lib = "mi",
            fmesher.evolution = 2L,
            fmesher.evolution.warn = TRUE,
            fmesher.evolution.verbosity = "default",
            INLAjoint.features = FALSE,
            numa = FALSE,
            disable.values.warning = FALSE
        )
    )
}

## ----- P2: os.R, inla.os() --------------------------------------------------
## The OS cannot change within a session. inla.os("mac") runs `sw_vers` via
## system() on every call (and inla.os("linux") calls inla.os("mac")), so cache
## the answer per type.
inla.os.new <- function(type = c("linux", "mac", "mac.arm64", "windows", "else")) {
    if (missing(type)) {
        stop("Type of OS is required.")
    }
    type <- match.arg(type)
    envir <- inla.get.inlaEnv()
    key <- paste0("inla.os.cache.", type)
    val <- get0(key, envir = envir, inherits = FALSE)
    if (!is.null(val)) {
        return(val)
    }
    val <- inla.os.uncached(type)
    assign(key, val, envir = envir)
    return(val)
}

## ----- P3: models.R, inla.model.properties() -----------------------------
## inla.trim.family() (two gsub + tolower) is applied to every model name of
## the section on every lookup. Cache the trimmed names per section next to
## the inla.models() cache (invalidated with it).
inla.model.trimmed.names <- function(section, models) {
    envir <- inla.get.inlaEnv()
    cache <- get0("inla.models.trimmed.names", envir = envir, inherits = FALSE)
    if (is.null(cache) || !identical(attr(cache, "version"), inla.version("version"))) {
        cache <- structure(list(), version = inla.version("version"))
    }
    ms <- cache[[section]]
    if (is.null(ms) || length(ms) != length(models)) {
        ms <- inla.trim.family(tolower(names(models)))
        cache[[section]] <- ms
        assign("inla.models.trimmed.names", cache, envir = envir)
    }
    ms
}

inla.model.properties.new <- function(model, section = NULL, stop.on.error = TRUE,
                                      ignore.case = FALSE) {
    if (is.null(section)) {
        stop("No 'section' given; please fix...")
    }
    if (is.null(model)) {
        stop("No 'model' given; please fix...")
    }
    mm <- inla.models()
    section <- match.arg(section, names(mm))
    models <- mm[names(mm) == section][[1]]
    m <- inla.model.properties.generic.new(
        inla.trim.family(model), models,
        stop.on.error, ignore.case,
        section = section,
        trimmed.names = inla.model.trimmed.names(section, models)
    )
    if (is.null(m)) {
        return(NULL)
    }
    return(m)
}

## Identical to the original except that `ms` may be supplied pre-trimmed.
## inla.trim.family() already lower-cases, so ignore.case does not change ms.
inla.model.properties.generic.new <- function(model, models, stop.on.error = TRUE,
                                              ignore.case = TRUE, section = "UKNOWN",
                                              trimmed.names = NULL) {
    m <- ifelse(ignore.case, tolower(model), model)
    if (is.null(trimmed.names)) {
        if (ignore.case) {
            ms <- tolower(names(models))
        } else {
            ms <- names(models)
        }
        ms <- inla.trim.family(ms)
    } else {
        ms <- trimmed.names
    }
    k <- grep(paste("^", m, "$", sep = ""), ms)
    if (length(k) == 0L) {
        if (stop.on.error) {
            stop(paste("Name '", model, "' is unknown. Valid choices are: ", inla.paste(ms), ".", sep = ""))
        }
        return(NULL)
    }
    ## status handling unchanged: delegate to the original for flagged models
    if (!is.null(models[[k]]$status)) {
        return(inla.model.properties.generic.orig(model, models, stop.on.error, ignore.case, section))
    }
    return(models[[k]])
}

## ----- P4: hyper.R, inla.set.hyper() --------------------------------------
## With hyper/initial/fixed/prior/param/hyper.default all NULL the function
## only validates and returns inla.model.properties(model, section)$hyper
## unchanged. Validate once per (section, model) and reuse.
inla.set.hyper.new <- function(model = NULL, section = NULL, hyper = NULL,
                               initial = NULL, fixed = NULL, prior = NULL,
                               param = NULL, debug = FALSE, hyper.default = NULL) {
    if (!debug && is.null(hyper) && is.null(initial) && is.null(fixed) &&
        is.null(prior) && is.null(param) && is.null(hyper.default) &&
        !is.null(section) && is.character(model) && length(model) == 1L) {
        envir <- inla.get.inlaEnv()
        mm <- inla.models()
        section <- match.arg(section, names(mm))
        cache <- get0("inla.set.hyper.cache", envir = envir, inherits = FALSE)
        if (is.null(cache) || !identical(attr(cache, "version"), inla.version("version"))) {
            cache <- structure(list(), version = inla.version("version"))
        }
        key <- paste(section, inla.trim.family(model), sep = "\r")
        val <- cache[[key]]
        if (is.null(val)) {
            val <- list(inla.set.hyper.orig(model = model, section = section))
            cache[[key]] <- val
            assign("inla.set.hyper.cache", cache, envir = envir)
        }
        return(val[[1L]])
    }
    inla.set.hyper.orig(model = model, section = section, hyper = hyper,
                        initial = initial, fixed = fixed, prior = prior,
                        param = param, debug = debug, hyper.default = hyper.default)
}

apply_patches <- function(e, which = c("P1", "P2", "P3", "P4")) {
    pe <- environment(apply_patches)
    put <- function(name, fn) {
        environment(fn) <- e
        assign(name, compiler::cmpfun(fn), envir = e)
    }
    if ("P1" %in% which) put("inla.getOption.default", pe$inla.getOption.default.new)
    if ("P2" %in% which) {
        put("inla.os.uncached", get("inla.os", envir = e))
        put("inla.os", pe$inla.os.new)
    }
    if ("P3" %in% which) {
        put("inla.model.properties.generic.orig", get("inla.model.properties.generic", envir = e))
        put("inla.model.trimmed.names", pe$inla.model.trimmed.names)
        put("inla.model.properties.generic.new", pe$inla.model.properties.generic.new)
        put("inla.model.properties", pe$inla.model.properties.new)
    }
    if ("P4" %in% which) {
        put("inla.set.hyper.orig", get("inla.set.hyper", envir = e))
        put("inla.set.hyper", pe$inla.set.hyper.new)
    }
    invisible(e)
}
