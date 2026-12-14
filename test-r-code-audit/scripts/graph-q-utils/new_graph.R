## Proposed vectorised replacements for R/read.graph.R and R/graph.matrix.R

`inla.add.graph.cc` <- function(...) {
    args <- list(...)
    if (length(args) == 0L) {
        return(NULL)
    }
    if (inherits(args[[1L]], "inla.graph")) {
        graph <- args[[1L]]
    } else {
        graph <- inla.read.graph(...)
    }

    cc <- list(id = NA, n = NA, nodes = NA)
    n <- graph$n
    nbs <- graph$nbs

    ## Breadth-first search, one whole frontier at a time
    s <- integer(n)
    k <- 0L
    for (i in seq_len(n)) {
        if (s[i] == 0L) {
            k <- k + 1L
            s[i] <- k
            front <- i
            repeat {
                nb <- unlist(nbs[front], use.names = FALSE)
                nb <- nb[s[nb] == 0L]
                if (length(nb) == 0L) break
                nb <- nb[!duplicated(nb)]
                s[nb] <- k
                front <- nb
            }
        }
    }

    cc$id <- s
    cc$n <- max(s)
    cc$nodes <- unname(split(seq_len(n), factor(s, levels = seq_len(cc$n))))

    single <- tabulate(s, nbins = cc$n) == 1L
    s[single[s]] <- NA
    cc$mean <- factor(s, exclude = NA)

    graph$cc <- cc
    return(graph)
}

## parse the integer stream of a graph file (ascii or binary); 's' excludes the magic
`inla.graph.parse.ints` <- function(s, size.only = FALSE)
{
    n <- s[1L]
    if (size.only) {
        return(n)
    }
    ## record start positions: a cheap scalar loop, the rest is vectorised
    pos <- integer(n)
    k <- 2L
    ls <- length(s)
    for (r in seq_len(n)) {
        pos[r] <- k
        k <- k + 2L + s[k + 1L]
    }
    node <- s[pos]
    offset <- if (any(node == 0L)) 1L else 0L
    node <- node + offset
    stopifnot(all(node >= 1L & node <= n))
    stopifnot(k - 1L == ls)
    cnt <- s[pos + 1L]
    g <- list(n = n, nnbs = numeric(n), nbs = rep(list(numeric()), n))
    g$nnbs[node] <- cnt
    has <- cnt > 0L
    if (any(has)) {
        cnt.h <- cnt[has]
        from <- pos[has] + 2L
        ## sequence(cnt.h, from) without needing R >= 4.0
        idx <- rep(from - cumsum(c(0L, cnt.h[-length(cnt.h)])), cnt.h) + seq_len(sum(cnt.h)) - 1L
        vals <- s[idx] + offset
        grp <- rep(seq_along(cnt.h), cnt.h)
        lst <- split(vals, factor(grp, levels = seq_along(cnt.h)))
        ## later records overwrite earlier ones, as in the sequential loop
        g$nbs[node[has]] <- unname(lst)
    }
    class(g) <- "inla.graph"
    g <- inla.add.graph.cc(g)
    return(g)
}

`inla.read.graph` <- function(..., size.only = FALSE)
{
    `inla.read.graph.ascii.internal` <- function(filename, offset = 0L, size.only = FALSE) {
        stopifnot(file.exists(filename))
        s <- readLines(filename)
        if (length(s) == 0L) {
            return(NULL)
        }
        s <- gsub("#.*$", "", s)
        s <- as.integer(unlist(strsplit(s, "[ \t]+"), use.names = FALSE))
        s <- s[!is.na(s)]
        return(inla.graph.parse.ints(s, size.only = size.only))
    }

    `inla.read.graph.binary.internal` <- function(filename, offset = 0L, size.only = FALSE) {
        stopifnot(file.exists(filename))
        fp <- gzfile(filename, "rb")
        on.exit(close(fp))
        s <- readBin(fp, integer(), n = 1L)
        if (length(s) == 0L || s[1L] != inla.graph.binary.file.magic()) {
            return(NULL)
        }
        if (size.only) {
            return(readBin(fp, integer(), n = 1L))
        }
        ## single pass over the (possibly compressed) file
        chunks <- list()
        repeat {
            ch <- readBin(fp, integer(), n = 2^20)
            if (length(ch) == 0L) break
            chunks[[length(chunks) + 1L]] <- ch
        }
        s <- unlist(chunks)
        return(inla.graph.parse.ints(s, size.only = FALSE))
    }

    `inla.matrix2graph.internal` <- function(Q, size.only = FALSE) {
        if (missing(Q)) {
            return(NULL)
        }
        n <- dim(Q)
        if (size.only) {
            return(n[1L])
        }
        Q <- inla.as.dgTMatrix(Q)
        if (n[1] != n[2]) {
            stop(paste("Matrix must be a square matrix, dim(Q) =", dim(Q)))
        }
        n <- dim(Q)[1]
        g <- list(n = n, nnbs = numeric(n), nbs = rep(list(numeric()), n), graph.file = NA)

        diag(Q) <- 1
        Q <- inla.as.sparse(Q)
        ## entries are column-major, so a stable order on the row gives sorted
        ## neighbours within each row
        ii <- Q@i + 1L
        jj <- Q@j + 1L
        hash.len <- tabulate(ii, nbins = n)
        stopifnot(all(hash.len > 0L))
        keep <- (Q@x != 0.0) & (jj != ii)
        keep[is.na(keep)] <- TRUE ## NA entries stay, as in the loop
        ord <- order(ii[keep])
        nb <- split(jj[keep][ord], factor(ii[keep][ord], levels = seq_len(n)))
        nb <- unname(nb)
        nb[hash.len <= 1L] <- list(numeric())
        g$nbs <- nb
        g$nnbs <- as.numeric(lengths(nb))
        class(g) <- "inla.graph"
        g <- inla.add.graph.cc(g)
        return(g)
    }

    args <- list(...)
    graph <- args[[1L]]

    if (is.character(graph) || length(args) > 1L ||
        (is.numeric(graph) && !(is.matrix(graph) || is(graph, "Matrix")))) {
        graph <- paste(as.character(graph))
        if (length(graph) == 1L && file.exists(graph)) {
            g <- inla.read.graph.binary.internal(..., size.only = size.only)
            if (is.null(g)) {
                g <- inla.read.graph.ascii.internal(..., size.only = size.only)
            }
            return(g)
        } else {
            tfile <- tempfile()
            cat(unlist(args), sep = "\n", file = tfile, append = FALSE)
            g <- inla.read.graph(tfile, size.only = size.only)
            unlink(tfile)
            return(g)
        }
    } else if (inherits(graph, "inla.graph")) {
        if (size.only) {
            return(graph$n)
        } else {
            return(graph)
        }
    } else if (inherits(graph, "nb")) {
        inla.require("spdep", stop.on.error = TRUE)
        Q <- spdep::nb2listw(graph, style = "B", zero.policy = TRUE)
        Q <- inla.as.sparse(as(Q, "symmetricMatrix"))
        return(inla.matrix2graph.internal(Q, size.only = size.only))
    } else {
        return(inla.matrix2graph.internal(..., size.only = size.only))
    }
}

`inla.write.graph` <- function(graph, filename = "graph.dat", mode = c("binary", "ascii"), ...)
{
    `inla.write.graph.ascii.internal` <- function(graph, filename = "graph.dat") {
        ## identical bytes to cat(i, nnbs[i], nbs[[i]], "\n") per node. cat()
        ## formats each number on its own with 7 significant digits, which for
        ## integers and for whole doubles below 1e5 is as.character(as.integer())
        fmt <- function(x) {
            if (is.integer(x)) {
                return(as.character(x))
            }
            if (isTRUE(all(x == round(x) & abs(x) < 1e5, na.rm = TRUE))) {
                return(as.character(as.integer(x)))
            }
            return(vapply(x, function(xx) format.default(xx, digits = 7L), ""))
        }
        n <- graph$n
        nbs.txt <- vapply(graph$nbs, function(x) {
            if (is.null(x)) "" else if (length(x)) paste0(paste(fmt(x), collapse = " "), " ") else " "
        }, "")
        lines <- paste0(seq_len(n), " ", fmt(graph$nnbs), " ", nbs.txt)
        writeLines(c(paste0(fmt(n), " "), lines), filename)
        return(filename)
    }

    `inla.write.graph.binary.internal` <- function(graph, filename = "graph.dat") {
        n <- graph$n
        body <- unlist(rbind(as.list(seq_len(n)), as.list(graph$nnbs[seq_len(n)]), graph$nbs[seq_len(n)]),
                       use.names = FALSE)
        fd <- file(filename, "wb")
        writeBin(as.integer(c(inla.graph.binary.file.magic(), n, body)), fd)
        close(fd)
        return(filename)
    }

    mode <- match.arg(mode)
    g <- inla.read.graph(graph, ...)
    if (mode == "binary") {
        return(invisible(inla.write.graph.binary.internal(g, filename)))
    } else if (mode == "ascii") {
        return(invisible(inla.write.graph.ascii.internal(g, filename)))
    } else {
        stopifnot(FALSE)
    }
}

`inla.graph2matrix` <- function(graph, ...) {
    g <- inla.read.graph(graph, ...)
    i <- rep(1:g$n, 1L + g$nnbs)
    j <- unlist(rbind(as.list(seq_len(g$n)), g$nbs), use.names = FALSE)
    stopifnot(length(i) == length(j))
    Q <- inla.as.dgTMatrix(sparseMatrix(i = i, j = j, x = rep(1, length(i))))
    return(Q)
}
