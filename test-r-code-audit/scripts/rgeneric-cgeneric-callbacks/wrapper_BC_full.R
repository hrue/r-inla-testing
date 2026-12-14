## ----- Full drop-in inla.rgeneric.wrapper() with proposals A and B -----------
## Defined inside local() so that the helpers and the pattern cache travel with
## the function when it is saved into the rgeneric RData file.
inla.rgeneric.wrapper.BC <- local({
    cache <- new.env()
    ## last Q results per model, keyed on theta (most recent first)
    qmemo <- new.env()
    qmemo.size <- 2L

    as.csc <- function(A) {
        if (inherits(A, "dgCMatrix")) {
            return(A)
        }
        if (inherits(A, "dgTMatrix")) {
            return(as(A, "CsparseMatrix"))
        }
        if (inherits(A, "dsCMatrix")) {
            return(if (A@uplo == "U") A else t(A))
        }
        if (!inherits(A, "Matrix")) {
            A <- as(A, "Matrix")
        }
        as(as(as(A, "dMatrix"), "generalMatrix"), "CsparseMatrix")
    }

    upper <- function(Q) {
        n <- Q@Dim[1L]
        stopifnot(n == Q@Dim[2L])
        j <- rep.int(seq.int(0L, length.out = n), diff(Q@p))
        keep <- Q@i <= j
        if (all(keep)) {
            list(n = n, i = Q@i, j = j, x = Q@x)
        } else {
            idx <- which(keep)
            list(n = n, i = Q@i[idx], j = j[idx], x = Q@x[idx])
        }
    }

    function(cmd = c("graph", "Q", "mu", "initial", "log.norm.const", "log.prior", "quit"),
             model, theta = NULL) {
        ## the proxy written by the inla program calls INLA::inla.rgeneric.wrapper(),
        ## which loads the INLA namespace (and Matrix) as a side effect. Mimic that
        ## here, since in the proposal this function lives inside INLA anyway.
        if (!isNamespaceLoaded("INLA")) loadNamespace("INLA")
        debug.cat <- function(...) {
            if (debug) {
                cat(c("Rgeneric: ", ..., "\n"), file = stderr())
            }
        }
        model.orig <- model
        if (is.character(model)) {
            model <- get(model, envir = parent.frame())
        }
        stopifnot(inherits(model, "inla.rgeneric.f"))
        key <- if (is.character(model.orig)) model.orig else NULL
        debug <- !(is.null(model$debug) || !model$debug)
        cmd <- match.arg(cmd)
        if (cmd == "Q" && !is.null(key)) {
            m <- qmemo[[key]]
            for (k in seq_along(m)) {
                if (identical(m[[k]]$theta, theta)) {
                    return(m[[k]]$result)
                }
            }
        }
        res <- do.call(model$definition, args = list(cmd = cmd, theta = theta))

        if (cmd == "Q") {
            if (model$optimize) {
                result <- c(-1, length(res), res)
            } else {
                Q <- as.csc(res)
                cc <- if (is.null(key)) NULL else cache[[key]]
                if (!is.null(cc) && identical(Q@p, cc$gp) && identical(Q@i, cc$gi)) {
                    if (is.null(cc$idx)) {
                        cc$idx <- which(Q@i <= rep.int(seq.int(0L, length.out = Q@Dim[1L]), diff(Q@p)))
                        assign(key, cc, envir = cache)
                    }
                    result <- c(-1, cc$len, Q@x[cc$idx])
                } else {
                    u <- upper(Q)
                    result <- c(u$n, length(u$i), u$i, u$j, u$x)
                }
            }
        } else if (cmd == "graph") {
            diag(res) <- 1
            G <- as.csc(res)
            u <- upper(G)
            if (!is.null(key)) {
                assign(key, list(gp = G@p, gi = G@i, len = length(u$i)), envir = cache)
            }
            result <- c(u$n, length(u$i), u$i, u$j)
        } else if (cmd == "mu") {
            result <- c(length(res), res)
        } else if (cmd == "initial") {
            result <- c(length(res), res)
        } else if (cmd %in% c("log.norm.const", "log.prior")) {
            result <- c(res)
        } else {
            result <- NULL
        }
        result <- as.numeric(result)
        if (cmd == "Q" && !is.null(key)) {
            assign(key, c(list(list(theta = theta, result = result)), head(qmemo[[key]], qmemo.size - 1L)),
                envir = qmemo)
        }
        return(result)
    }
})
