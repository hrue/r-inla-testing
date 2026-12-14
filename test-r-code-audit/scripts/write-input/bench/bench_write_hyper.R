## Benchmark: inla.write.hyper() per hyperparameter does 2 deparse() for the ini
## file and then 6 x eval(parse(text = gsub(..., deparse(f)))) to substitute
## REPLACE.ME.* into to.theta/from.theta, even though only 18 of ~1300 default
## mappings contain REPLACE.ME. It also issues 7-8 cat(append = TRUE) per hyper.
## Proposed: deparse once per function, substitute all three tokens in one pass,
## re-parse only when the source contains "REPLACE.ME", and write the lines with a
## single cat().
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/write-input/common.R")
e <- load_repo(c("utils.R", "sections.R"))

e$inla.write.hyper.new <- function(hyper, file, prefix = "", data.dir, ngroup = -1L, low = -Inf, high = Inf) {
    stopifnot(!missing(hyper))
    stopifnot(!missing(file))
    if (is.null(hyper) || length(hyper) == 0L) {
        return()
    }
    len <- length(hyper)
    ng <- paste("ngroup=", as.integer(ngroup), sep = "")
    for (k in 1L:len) {
        suff <- if (len == 1L) "" else as.character(k - 1L)
        out <- c(paste0(prefix, "initial", suff, " = ", hyper[[k]]$initial, "\n"),
                 paste0(prefix, "fixed", suff, " = ", as.numeric(hyper[[k]]$fixed), "\n"),
                 paste0(prefix, "hyperid", suff, " = ", as.numeric(hyper[[k]]$hyperid), "\n"))
        tmp.prior <- ""
        if (inla.is.rprior(hyper[[k]]$prior)) {
            ## unchanged rprior branch (rare), kept as in the original
            stop("rprior branch omitted in this benchmark")
        } else {
            tmp.prior <- gsub("\n", "", hyper[[k]]$prior)
            tmp.prior <- gsub("^[ \t]+", "", tmp.prior)
            tmp.prior <- gsub(";*[ \t]*$", "", tmp.prior)
            tmp.prior <- gsub("return[ \t]+\\(", "return(", tmp.prior)
            if (length(grep("^(expression|table)[ \t]*:", tolower(tmp.prior))) == 0L) {
                tmp.prior <- inla.trim.family(tmp.prior)
            }
            if (length(grep("^table:", tmp.prior)) > 0) {
                stop("table branch omitted in this benchmark")
            } else {
                out <- c(out, paste0(prefix, "prior", suff, " = ", tmp.prior, "\n"))
            }
            out <- c(out, paste0(prefix, "parameters", suff, " = ", inla.paste(hyper[[k]]$param), "\n"))
        }
        if (inla.one.of(tmp.prior, c("pcgevtail", "pcegptail"))) {
            low <- hyper[[k]]$param[2]
            high <- hyper[[k]]$param[3]
        }
        lo <- paste("low=", as.numeric(low), sep = "")
        hi <- paste("high=", as.numeric(high), sep = "")
        subst <- function(s) {
            s <- gsub("REPLACE.ME.ngroup", ng, s)
            s <- gsub("REPLACE.ME.low", lo, s)
            gsub("REPLACE.ME.high", hi, s)
        }
        ## same substitution order as the original for each function
        to.t <- subst(inla.function2source(hyper[[k]]$to.theta))
        from.t <- subst(inla.function2source(hyper[[k]]$from.theta))
        out <- c(out, paste0(prefix, "to.theta", suff, " = ", to.t, "\n"),
                 paste0(prefix, "from.theta", suff, " = ", from.t, "\n"))
        cat(out, file = file, append = TRUE, sep = "")
        for (fn in c("from.theta", "to.theta")) {
            src <- inla.function2source(hyper[[k]][[fn]], newline = "\n")
            if (grepl("REPLACE.ME", src, fixed = TRUE)) {
                hyper[[k]][[fn]] <- eval(parse(text = subst(src)))
            } else {
                ## the original always re-parses, which drops attributes (srcref,
                ## inla.read.only); do the same without the parse
                f <- hyper[[k]][[fn]]
                attributes(f) <- NULL
                hyper[[k]][[fn]] <- f
            }
        }
    }
    return(hyper)
}
environment(e$inla.write.hyper.new) <- e

lat <- inla.models()$latent
models <- c("iid", "rw2", "bym2", "ar1", "generic3", "iidkd", "ar")
hypers <- lapply(models, function(m) lat[[m]]$hyper)
names(hypers) <- models
nh <- sum(lengths(hypers))
run <- function(fun, reps = 20, ngroup = 3L) {
    f <- tempfile(tmpdir = wd_root); file.create(f)
    res <- NULL
    t <- system.time(for (r in 1:reps) res <- lapply(hypers, function(h) fun(h, f, data.dir = wd_root, ngroup = ngroup)))[["elapsed"]]
    txt <- readLines(f); unlink(f)
    list(t = t / reps, txt = txt, res = res)
}
a <- run(e$inla.write.hyper); b <- run(e$inla.write.hyper.new)
stopifnot(identical(a$txt, b$txt))
## returned functions behave identically (environments differ by construction in the original)
for (m in models) for (k in seq_along(a$res[[m]])) for (fn in c("to.theta", "from.theta")) {
    x <- c(0.3, 0.5, 0.9)
    va <- try(a$res[[m]][[k]][[fn]](x), silent = TRUE); vb <- try(b$res[[m]][[k]][[fn]](x), silent = TRUE)
    stopifnot(identical(va, vb) || (inherits(va, "try-error") && inherits(vb, "try-error")))
    da <- deparse(a$res[[m]][[k]][[fn]]); db <- deparse(b$res[[m]][[k]][[fn]]); if (!identical(da, db)) { cat("DIFF", m, k, fn, "\n"); print(da); print(db); print(attributes(b$res[[m]][[k]][[fn]])); stop() }
}
cat(sprintf("%d hyperparameters (%s): current %.1f ms, proposed %.1f ms per pass (x%.1f), %.2f ms/hyper saved; ini text identical, returned functions deparse identically\n",
            nh, paste(models, collapse = ","), 1e3 * a$t, 1e3 * b$t, a$t / b$t, 1e3 * (a$t - b$t) / nh))
