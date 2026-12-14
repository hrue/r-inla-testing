################################################################################
#
# Proposed replacement for the "Q" and "graph" branches of
# inla.rgeneric.wrapper(). Sourced into an environment whose parent is
# asNamespace("INLA"), next to the repository version, so the two can be
# compared on the same inputs.
#
################################################################################

## ----- A: stateless fast extraction of the upper triangle ---------------------

## Return a dgCMatrix with unique, column-sorted entries, equal to
## as(inla.as.sparse(A), "CsparseMatrix") but without the four S4 coercions
## and the final C -> T expansion for the common classes.
`rgeneric.as.csc` <- function(A) {
    if (inherits(A, "dgCMatrix")) {
        return(A)
    }
    if (inherits(A, "dgTMatrix")) {
        return(as(A, "CsparseMatrix"))
    }
    if (inherits(A, "dsCMatrix")) {
        ## stored triangle is the upper one, or becomes it after t()
        return(if (A@uplo == "U") A else t(A))
    }
    if (!inherits(A, "Matrix")) {
        A <- as(A, "Matrix")
    }
    as(as(as(A, "dMatrix"), "generalMatrix"), "CsparseMatrix")
}

## Upper-triangle (i <= j) triplets in column-major order, zero-based
`rgeneric.upper` <- function(Q) {
    n <- Q@Dim[1L]
    stopifnot(n == Q@Dim[2L])
    j <- rep.int(seq.int(0L, length.out = n), diff(Q@p))
    keep <- Q@i <= j
    if (all(keep)) {
        list(n = n, i = Q@i, j = j, x = Q@x, idx = NULL)
    } else {
        idx <- which(keep)
        list(n = n, i = Q@i[idx], j = j[idx], x = Q@x[idx], idx = idx)
    }
}

`rgeneric.Q.A` <- function(res) {
    u <- rgeneric.upper(rgeneric.as.csc(res))
    c(u$n, length(u$i), u$i, u$j, u$x)
}

`rgeneric.graph.A` <- function(res) {
    diag(res) <- 1
    u <- rgeneric.upper(rgeneric.as.csc(res))
    as.numeric(c(u$n, length(u$i), u$i, u$j))
}

## ----- B: A plus a per-model pattern cache and automatic optimized output -----

`rgeneric.cache` <- new.env()

`rgeneric.graph.B` <- function(res, key) {
    diag(res) <- 1
    G <- rgeneric.as.csc(res)
    u <- rgeneric.upper(G)
    if (!is.null(key)) {
        ## remember the pattern that the inla program builds its graph from
        assign(key, list(gp = G@p, gi = G@i, len = length(u$i)), envir = rgeneric.cache)
    }
    as.numeric(c(u$n, length(u$i), u$i, u$j))
}

`rgeneric.Q.B` <- function(res, key) {
    Q <- rgeneric.as.csc(res)
    cc <- if (is.null(key)) NULL else rgeneric.cache[[key]]
    if (!is.null(cc) && identical(Q@p, cc$gp) && identical(Q@i, cc$gi)) {
        ## same sparsity pattern as the graph: send only the values, in the
        ## column-major upper-triangle order the inla program already holds
        if (is.null(cc$idx)) {
            cc$idx <- which(Q@i <= rep.int(seq.int(0L, length.out = Q@Dim[1L]), diff(Q@p)))
            assign(key, cc, envir = rgeneric.cache)
        }
        return(c(-1, cc$len, Q@x[cc$idx]))
    }
    u <- rgeneric.upper(Q)
    c(u$n, length(u$i), u$i, u$j, u$x)
}
