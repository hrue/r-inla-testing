## Proposed replacements: inla.writeLines / inla.readLines (R/utils.R),
## inla.lattice2node (R/lattice2node.R), inla.graph.convert.2 (R/graph.convert.R)

`inla.writeLines` <- function(filename, lines) {
    ## same bytes as the per-line loop: int32 count, then per line the
    ## int32 nchar() and the characters. One writeBin() call
    len <- length(lines)
    nc <- nchar(lines)
    fp <- file(filename, "wb")
    on.exit(close(fp))
    writeBin(len, fp)
    if (len == 0L) {
        return(invisible())
    }
    nc.raw <- split(writeBin(nc, raw()), rep(seq_len(len), each = 4L))
    ch.raw <- lapply(as.character(lines), charToRaw)
    writeBin(unlist(rbind(nc.raw, ch.raw), use.names = FALSE), fp)
    return(invisible())
}

`inla.readLines` <- function(filename) {
    if (!file.exists(filename)) {
        return(NULL)
    }
    fp <- file(filename, "rb")
    on.exit(close(fp))
    len <- readBin(fp, integer(), n = 1L)
    lines <- character(len)
    if (len == 0L) {
        return(lines)
    }
    bytes <- readBin(fp, raw(), n = file.size(filename))
    ## walk the records: one cheap scalar loop, strings are cut out afterwards
    start <- integer(len)
    nc <- integer(len)
    p <- 1L
    nb <- length(bytes)
    ints <- function(at) readBin(bytes[at:(at + 3L)], integer(), n = 1L)
    for (i in seq_len(len)) {
        nc[i] <- ints(p)
        start[i] <- p + 4L
        p <- p + 4L + nc[i]
    }
    lines <- vapply(seq_len(len), function(i) {
        if (nc[i] > 0L) rawToChar(bytes[start[i]:(start[i] + nc[i] - 1L)]) else ""
    }, "")
    return(lines)
}

`inla.lattice2node` <- function(irow, icol, nrow, ncol) {
    stopifnot(nrow > 0 && ncol > 0)
    ## the formula is already vectorised; the sapply branch for
    ## length(irow) == length(icol) > 1 gave the same numbers
    return((irow - 1) + (icol - 1) * nrow + 1)
}

`inla.lattice2node.mapping` <- function(nrow, ncol) {
    stopifnot(nrow > 0 && ncol > 0)
    mapping <- matrix(NA, nrow = nrow, ncol = ncol)
    mapping[] <- (row(mapping) - 1) + (col(mapping) - 1) * nrow + 1
    return(mapping)
}
