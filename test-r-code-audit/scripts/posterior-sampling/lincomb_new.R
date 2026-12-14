################################################################################
#
# Proposed faster inla.make.lincombs(). Same output as R/lincomb.R. Changes:
#   1. sparse (dgTMatrix) arguments: rows are located once with a stable
#      order() + tabulate() instead of which(A@i == row - 1) per row, which
#      was O(nnz) per row and O(n * nnz) in total.
#   2. dense matrix arguments: transpose once, so each row is a contiguous
#      column read.
#   3. class tests (is()) and names(arg) are hoisted out of the per-row loop.
# Must be sys.source()d into an environment whose parent is
# asNamespace("INLA").
#
################################################################################

`inla.make.lincombs` <- function(...) {
    arg <- match.call(expand.dots = TRUE)
    if (all(is.null(names(arg)))) {
        arg <- eval(parse(text = arg[2]),
                    envir = parent.frame(),
                    enclos = environment(list(...))
                    )
    }

    values <- list()
    is.m <- numeric(length(arg))
    n <- -1
    for (k in seq_along(arg)) {
        if (names(arg)[k] != "") {
            values[[k]] <- eval(arg[[k]], envir = parent.frame(), enclos = environment(list(...)))
            if (is.matrix(values[[k]]) || is(values[[k]], "Matrix")) {
                if (is(values[[k]], "Matrix")) {
                    values[[k]] <- inla.as.dgTMatrix(values[[k]])
                }
                stopifnot(nrow(values[[k]]) == n || n < 0)
                n <- nrow(values[[k]])
                is.m[k] <- TRUE
            } else {
                stopifnot(length(values[[k]]) == n || n < 0)
                values[[k]][is.na(values[[k]])] <- 0
                n <- length(values[[k]])
                is.m[k] <- FALSE
            }
        }
    }
    name <- paste("lc", inla.num(1:n), sep = "")

    ## per-argument row accessors, built once
    arg.names <- names(arg)
    n.arg <- length(arg)
    kind <- character(n.arg)  # "", "vec", "dense", "sparse"
    acc <- vector("list", n.arg)
    for (k in seq_along(arg)) {
        if (arg.names[k] == "") next
        if (!is.m[k]) {
            kind[k] <- "vec"
        } else if (is(values[[k]], "dgTMatrix")) {
            kind[k] <- "sparse"
            A <- values[[k]]
            ord <- order(A@i, method = "radix")  # stable: keeps storage order within a row
            cnt <- tabulate(A@i + 1L, nbins = n)
            acc[[k]] <- list(ord = ord, start = cumsum(c(0L, cnt))[seq_len(n)],
                             cnt = cnt, j = A@j + 1, x = A@x)
        } else {
            kind[k] <- "dense"
            acc[[k]] <- t(values[[k]])
        }
    }

    lc <- lapply(1:n, function(idx) {
        f.arg <- list()
        f.arg[[n.arg]] <- list
        for (k in seq_len(n.arg)) {
            switch(kind[k],
                vec = {
                    ff.arg <- list(list(weight = values[[k]][idx]))
                },
                sparse = {
                    a <- acc[[k]]
                    ii <- a$ord[a$start[idx] + seq_len(a$cnt[idx])]
                    ff.arg <- list(list(idx = a$j[ii], weight = a$x[ii]))
                },
                dense = {
                    value <- acc[[k]][, idx]
                    ii <- which(!is.na(value) & (value != 0))
                    ff.arg <- list(list(idx = ii, weight = value[ii]))
                },
                next
            )
            names(ff.arg) <- arg.names[k]
            f.arg[[k]] <- ff.arg
        }
        if (is.null(f.arg[[1]][[1]])) {
            f.arg[[1]] <- NULL
        }
        return(f.arg)
    })
    names(lc) <- name
    return(lc)
}
