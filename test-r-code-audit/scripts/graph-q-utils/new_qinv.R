## Proposed leaner inla.qinv (same pattern applies to inla.qsolve, inla.qlogdet,
## inla.qreordering): parse num.threads once, no OS branching (both branches
## ran the identical command), and set the static INLA_* environment variables
## once per session instead of on every call
`inla.q.static.env` <- function() {
    envir <- inla.get.inlaEnv()
    if (!exists("q.static.env.done", envir = envir, inherits = FALSE)) {
        inla.set.environment()
        assign("q.static.env.done", TRUE, envir = envir)
    }
    return(invisible())
}

`inla.qinv` <- function(Q, constr, reordering = INLA::inla.reorderings(),
                        num.threads = NULL)
{
    t.dir <- inla.tempdir()
    smtp <- match.arg(inla.getOption("smtp"), c("stiles", "taucs", "band", "default"))
    if (smtp == "stiles") smtp <- "taucs"
    if (is.null(num.threads)) {
        num.threads <- inla.getOption("num.threads")
    }
    nts <- strsplit(inla.parse.num.threads(num.threads), ":")[[1]]
    cores <- c(max(1, as.integer(nts[1])), max(1, as.integer(nts[2])))
    nt <- paste0("-t", prod(cores))

    Q <- inla.sparse.check(Q)
    if (is(Q, "dgTMatrix")) {
        qinv.file <- inla.write.fmesher.file(Q, filename = inla.tempfile(tmpdir = t.dir))
    } else if (is.character(Q)) {
        qinv.file <- Q
    } else {
        stop("This chould not happen.")
    }
    constr.file <- inla.tempfile(tmpdir = t.dir)
    if (!missing(constr) && !is.null(constr)) {
        stopifnot(is.list(constr))
        A <- as.matrix(constr$A)
        e <- as.numeric(constr$e)
        stopifnot(ncol(A) == ncol(Q))
        stopifnot(nrow(A) == length(e))
        xx <- matrix(c(nrow(A), c(A), c(e)), ncol = 1)
        inla.write.fmesher.file(xx, filename = constr.file)
    }
    if (is.list(reordering)) {
        reordering <- reordering$name
    }
    reordering <- match.arg(reordering)

    inla.q.static.env()
    env <- inla.run.environment.set()
    out.file <- inla.tempfile(tmpdir = t.dir)
    s <- system(paste(
        shQuote(inla.call.no.remote()), "-s -m qinv",
        "-r", reordering, "-S", smtp, nt,
        qinv.file, constr.file, out.file
    ), intern = TRUE)
    inla.run.environment.unset(env)
    Qinv <- inla.read.fmesher.file(out.file)
    unlink(t.dir, recursive = TRUE)
    return(Qinv)
}
