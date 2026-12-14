## Proposed replacements (base R only). Source into an env whose parent is
## asNamespace("INLA") after the repository files, so these override them.

`inla.read.binary.file` <- function(file, silent = TRUE)
{
    if (file.exists(file)) {
        len <- file.info(file)$size
        fp <- file(file, "rb")
        on.exit(close(fp))
        ## n is the number of doubles, not the number of bytes
        xx <- readBin(fp, numeric(), n = len %/% 8)
        ## anyNA() is TRUE for NaN as well and is a fast scan
        if (anyNA(xx)) {
            xx[is.nan(xx)] <- NA
        }
    } else {
        if (!silent) {
            warning(paste("File does not exits: ", file))
        }
        xx <- NULL
    }
    return(xx)
}

## Same result as inla.interpret.vector(), without the per-row loop
`inla.interpret.vector` <- function(xx, debug = FALSE)
{
    if (is.null(xx)) {
        return(NULL)
    }
    len <- length(xx)
    np <- as.integer(xx[2L])
    np2 <- 2L * np + 2L
    stopifnot((len %% np2) == 0L)
    m <- len %/% np2
    dim(xx) <- c(np2, m)
    ## rows 3:np2 of the record matrix are (p1, q1, p2, q2, ...). Transposing
    ## the np x 2 blocks gives the np x (2m) layout of the original.
    res <- xx[-(1:2), , drop = FALSE]
    dim(res) <- c(2L, np, m)
    res <- aperm(res, c(2L, 1L, 3L))
    dim(res) <- c(np, 2L * m)
    return(res)
}

## Only the 'value' columns, as an m x np matrix, plus the probabilities. This
## is what all callers actually use: t(xx[, seq(2L, len, by = 2L)]).
`inla.interpret.vector.values` <- function(xx)
{
    np <- as.integer(xx[2L])
    np2 <- 2L * np + 2L
    m <- length(xx) %/% np2
    dim(xx) <- c(np2, m)
    list(p = xx[seq.int(3L, np2, by = 2L), 1L],
         values = t(xx[seq.int(4L, np2, by = 2L), , drop = FALSE]))
}

`inla.interpret.vector.list` <- function(xx, debug = FALSE, colnames = NULL)
{
    if (is.null(xx)) {
        return(NULL)
    }
    len <- length(xx)
    np <- as.integer(xx[2L])
    np2 <- 2L * np + 2L
    regular <- FALSE
    if (!is.na(np) && np >= 1L && len >= np2 && len %% np2 == 0L) {
        m <- len %/% np2
        regular <- all(xx[seq.int(2L, by = np2, length.out = m)] == np)
    }
    dn <- if (is.null(colnames)) NULL else list(NULL, colnames)
    if (regular) {
        ## every marginal has np points: one shared attribute list
        at <- list(dim = c(np, 2L), dimnames = dn)
        base <- c(seq.int(3L, np2, by = 2L), seq.int(4L, np2, by = 2L))
        res <- lapply(seq.int(0L, by = np2, length.out = m),
                      function(off) `attributes<-`(xx[base + off], at))
    } else {
        ## variable number of points: scan offsets, then gather
        nps <- integer(len %/% 4L)
        inds <- integer(len %/% 4L)
        count <- 0L
        ind <- 2L
        while (ind < len) {
            count <- count + 1L
            np <- as.integer(xx[ind])
            inds[count] <- ind + 1L
            nps[count] <- np
            ind <- ind + 2L * np + 2L
        }
        res <- .mapply(function(s, k) {
            ii <- seq.int(s, by = 2L, length.out = k)
            `attributes<-`(xx[c(ii, ii + 1L)], list(dim = c(k, 2L), dimnames = dn))
        }, list(inds[seq_len(count)], nps[seq_len(count)]), NULL)
    }
    return(res)
}

## Build the summary data.frame of a 'predictor'-like directory in one go
## (summary.dat, quantiles.dat, mode.dat, cdf.dat, symmetric-kld.dat).
`inla.collect.summary.columns` <- function(subdir, files, kld = TRUE)
{
    sep <- .Platform$file.sep
    s <- inla.read.binary.file(paste0(subdir, sep, "summary.dat"))
    dim(s) <- c(3L, length(s) %/% 3L)
    cols <- list(mean = s[2L, ], sd = s[3L, ])
    add <- function(fnm, suffix) {
        if (fnm %in% files) {
            v <- inla.interpret.vector.values(inla.read.binary.file(paste0(subdir, sep, fnm)))
            nm <- if (is.null(suffix)) "mode" else paste0(as.character(v$p), suffix)
            for (k in seq_along(nm)) cols[[nm[k]]] <<- v$values[, k]
        }
    }
    add("quantiles.dat", "quant")
    add("mode.dat", NULL)
    add("cdf.dat", "cdf")
    if (kld) {
        k <- inla.read.binary.file(paste0(subdir, sep, "symmetric-kld.dat"))
        cols[["kld"]] <- k[seq.int(2L, length(k), by = 2L)]
    }
    cols
}

`inla.collect.predictor` <- function(results.dir, debug = FALSE)
{
    sep <- .Platform$file.sep
    alldir <- dir(results.dir)
    subdir <- paste0(results.dir, sep, "predictor")
    files <- dir(subdir)
    nm <- NULL
    if (length(files) > 3L) {
        size.info <- inla.collect.size(subdir)
        A <- (size.info$nrep == 2)
        n <- size.info$n
        nA <- size.info$Ntotal - size.info$n
        if (A) {
            nm <- c(paste0("APredictor.", inla.num(1L:nA)), paste0("Predictor.", inla.num(1L:n)))
            nm.summary <- nm
        } else {
            nm <- paste0("Predictor.", inla.num(1L:n))
            nm.summary <- if (size.info$Ntotal == n) nm else paste0("Predictor.", inla.num(1L:size.info$Ntotal))
        }
        cols <- inla.collect.summary.columns(subdir, files)
        summary.linear.predictor <- as.data.frame(do.call(cbind, cols))
        rownames(summary.linear.predictor) <- nm.summary
        rr <- inla.interpret.vector.list(inla.read.binary.file(paste0(subdir, sep, "marginal-densities.dat")),
                                         colnames = c("x", "y"))
        if (!is.null(rr)) names(rr) <- nm
        marginals.linear.predictor <- rr
    } else {
        summary.linear.predictor <- NULL
        marginals.linear.predictor <- NULL
        size.info <- NULL
    }

    summary.fitted.values <- NULL
    marginals.fitted.values <- NULL
    if ("predictor-user-scale" %in% alldir) {
        subdir <- paste0(results.dir, sep, "predictor-user-scale")
        files <- dir(subdir)
        if (length(files) > 3L) {
            ## the original code assumes the linear predictor was read (A, n, nA)
            fnm <- paste0("fitted.", nm)
            cols <- inla.collect.summary.columns(subdir, files, kld = FALSE)
            dd <- do.call(cbind, cols)
            rownames(dd) <- fnm
            summary.fitted.values <- as.data.frame(dd)
            rr <- inla.interpret.vector.list(inla.read.binary.file(paste0(subdir, sep, "marginal-densities.dat")),
                                             colnames = c("x", "y"))
            if (!is.null(rr)) names(rr) <- fnm
            marginals.fitted.values <- rr
        }
    }

    list(
        summary.linear.predictor = as.data.frame(summary.linear.predictor),
        marginals.linear.predictor = marginals.linear.predictor,
        summary.fitted.values = as.data.frame(summary.fitted.values),
        marginals.fitted.values = marginals.fitted.values,
        size.linear.predictor = size.info
    )
}

## CSC template for a fixed (i, j) pattern: sparseMatrix() is called once per
## file instead of once per configuration and matrix
`inla.sparse.template` <- function(i, j, n)
{
    P <- sparseMatrix(i = i, j = j, x = as.double(seq_along(i)), dims = c(n, n), index1 = FALSE, repr = "C")
    perm <- as.integer(P@x)
    if (length(perm) != length(i)) {
        ## duplicated (i, j) would be summed: keep the general path
        P <- NULL
    }
    list(P = P, perm = perm, n = n, nz = length(i))
}

`inla.sparse.fill` <- function(tmpl, i, j, x)
{
    if (is.null(tmpl$P) || length(x) != tmpl$nz) {
        ## either duplicates, or extra (transpose) entries were appended
        return(sparseMatrix(i = i, j = j, x = x, dims = c(tmpl$n, tmpl$n), index1 = FALSE, repr = "C"))
    }
    Q <- tmpl$P
    Q@x <- x[tmpl$perm]
    Q
}
