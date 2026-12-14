## Benchmark: inla.make.lincombs (sparse rows) + inla.lincomb.section writer
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/antipattern-sweep/load_repo.R")
e <- compile_env(load_repo())

## ----- Proposed inla.make.lincombs ------------------------------------------
## Identical to the repository version except that, for dgTMatrix arguments,
## the row -> triplet index is built once (stable radix order + tabulate)
## instead of which(A@i == row - 1) per row.
p <- new.env(parent = e)
p$inla.make.lincombs <- function(...) {
    arg <- match.call(expand.dots = TRUE)
    if (all(is.null(names(arg)))) {
        arg <- eval(parse(text = arg[2]), envir = parent.frame(), enclos = environment(list(...)))
    }
    values <- list()
    row.index <- list()
    is.m <- numeric(length(arg))
    n <- -1
    for (k in seq_along(arg)) {
        if (names(arg)[k] != "") {
            values[[k]] <- eval(arg[[k]], envir = parent.frame(), enclos = environment(list(...)))
            if (is.matrix(values[[k]]) || is(values[[k]], "Matrix")) {
                if (is(values[[k]], "Matrix")) {
                    values[[k]] <- inla.as.dgTMatrix(values[[k]])
                    A <- values[[k]]
                    ord <- order(A@i, method = "radix")  # stable
                    cnt <- tabulate(A@i + 1L, nbins = A@Dim[1L])
                    row.index[[k]] <- list(ord = ord, cnt = cnt, start = cumsum(c(0L, cnt))[seq_len(A@Dim[1L])])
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
    lc <- lapply(1:n, function(idx, ...) {
        f.arg <- list()
        f.arg[[length(arg)]] <- list
        for (k in seq_along(arg)) {
            if (names(arg)[k] != "") {
                var <- names(arg)[k]
                if (is.m[k]) {
                    if (is(values[[k]], "dgTMatrix")) {
                        ri <- row.index[[k]]
                        ii <- ri$ord[ri$start[idx] + seq_len(ri$cnt[idx])]
                        ff.arg <- list(list(idx = values[[k]]@j[ii] + 1, weight = values[[k]]@x[ii]))
                    } else {
                        value <- values[[k]][idx, ]
                        ii <- which(!is.na(value) & (value != 0))
                        ff.arg <- list(list(idx = ii, weight = value[ii]))
                    }
                } else {
                    ff.arg <- list(list(weight = values[[k]][idx]))
                }
                names(ff.arg) <- var
                f.arg[[k]] <- ff.arg
            }
        }
        if (is.null(f.arg[[1]][[1]])) f.arg[[1]] <- NULL
        return(f.arg)
    }, arg = arg, is.m = is.m, values = values)
    names(lc) <- name
    return(lc)
}

## ----- Proposed inla.lincomb.section ----------------------------------------
## One append connection for the ini file (instead of ~7 cat(append=TRUE) file
## opens per lincomb) and an O(n) duplicated() check instead of the O(n^2)
## `secname %in% prev.secnames` with a growing vector.
p$inla.lincomb.section <- function(file, data.dir, contr, lincomb) {
    if (!is.null(lincomb)) {
        fnm <- inla.tempfile(tmpdir = data.dir)
        file.create(fnm)
        fp.binary <- file(fnm, "wb")
        numlen <- inla.numlen(length(lincomb))
        nams <- names(lincomb)
        nlc <- length(lincomb)
        if (is.null(nams)) nams <- rep(NA_character_, nlc)
        use.num <- is.na(nams) | nams == ""
        secnames <- character(nlc)
        secnames[use.num] <- paste("lincomb.", inla.num(which(use.num), width = numlen), sep = "")
        secnames[!use.num] <- paste("lincomb.", nams[!use.num], sep = "")
        dup <- which(duplicated(secnames))
        if (length(dup) > 0L) {
            stop(paste("Duplicated name [", secnames[dup[1L]], "] in 'lincomb'; need unique names or NA or ''.", sep = ""))
        }
        fnm.new <- gsub(data.dir, "$inladatadir", fnm, fixed = TRUE)
        fp <- file(file, "a")
        on.exit(close(fp), add = TRUE)
        for (i in seq_len(nlc)) {
            secname <- secnames[i]
            lc <- lincomb[[i]]
            cat("\n", inla.secsep(secname), "\n", sep = "", file = fp)
            cat("type = lincomb\n", sep = " ", file = fp)
            cat("lincomb.order = ", i, "\n", sep = " ", file = fp)
            inla.write.boolean.field("verbose", contr$verbose, fp)
            cat("file.offset = ", as.integer(seek(fp.binary, where = NA)), "\n", sep = "", file = fp)
            writeBin(as.integer(length(lc)), fp.binary)
            for (j in seq_along(lc)) {
                lc.j.name <- as.character(names(lc[[j]]))
                lc.j <- lc[[j]][[1]]
                if (is.null(lc.j$idx) && length(lc.j$weight) == 1) lc.j$idx <- 1
                idx <- lc.j$idx[!is.na(lc.j$idx)]
                weight <- lc.j$weight[!is.na(lc.j$weight)]
                if (length(idx) == 0 || length(weight) == 0) {
                    stop(paste("lincomb", secname, "has only zero entries. This is not allowed"))
                }
                stopifnot(length(idx) == length(weight))
                writeBin(as.integer(nchar(lc.j.name)), fp.binary)
                writeBin(as.character(lc.j.name), fp.binary)
                writeBin(as.integer(length(idx)), fp.binary)
                writeBin(as.integer(idx), fp.binary)
                writeBin(as.double(weight), fp.binary)
            }
            cat("filename = ", fnm.new, "\n", sep = " ", file = fp)
            cat("\n", sep = " ", file = fp)
        }
        close(fp.binary)
    }
}

environment(p$inla.make.lincombs) <- p
environment(p$inla.lincomb.section) <- p
p <- compile_env(p)

## ----- Data -----------------------------------------------------------------
set.seed(1)
make_A <- function(nr, nc, k = 3) {
  i <- rep(seq_len(nr), each = k); j <- sample(nc, nr * k, TRUE)
  Matrix::sparseMatrix(i = i, j = j, x = runif(nr * k), dims = c(nr, nc))
}
run_section <- function(env, lc) {
  dd <- tempfile(); dir.create(dd); f <- file.path(dd, "Model.ini"); file.create(f)
  set.seed(42)  # tempfile names differ anyway; normalise below
  t <- system.time(env$inla.lincomb.section(file = f, data.dir = dd, contr = list(verbose = FALSE), lincomb = lc))[["elapsed"]]
  bin <- list.files(dd, pattern = "^file", full.names = TRUE)
  ini <- readLines(f); ini <- sub("filename = .*", "filename = X", ini)
  list(t = t, ini = ini, bin = unname(tools::md5sum(bin)))
}
res <- data.frame()
for (nr in c(2000, 5000, 20000)) {
  A <- make_A(nr, 5000)
  t1 <- system.time(lc1 <- e$inla.make.lincombs(spatial = A, x1 = rnorm(nr)))[["elapsed"]]
  t2 <- system.time(lc2 <- p$inla.make.lincombs(spatial = A, x1 = rnorm(nr)))[["elapsed"]]
  ## same random x1 needed for identical(): regenerate with fixed seed
  set.seed(7); x1 <- rnorm(nr)
  lc1 <- e$inla.make.lincombs(spatial = A, x1 = x1); lc2 <- p$inla.make.lincombs(spatial = A, x1 = x1)
  stopifnot(identical(lc1, lc2))
  s1 <- run_section(e, lc1); s2 <- run_section(p, lc1)
  stopifnot(identical(s1$ini, s2$ini), identical(s1$bin, s2$bin))
  res <- rbind(res, data.frame(n_lincomb = nr, make_cur = t1, make_new = t2, section_cur = s1$t, section_new = s2$t))
  print(tail(res, 1))
}
res$make_speedup <- res$make_cur / res$make_new
res$section_speedup <- res$section_cur / res$section_new
print(res)
## Duplicate-name error message parity
lcd <- lc1[1:3]; names(lcd) <- c("a", "b", "a")
m1 <- tryCatch(run_section(e, lcd), error = conditionMessage)
m2 <- tryCatch(run_section(p, lcd), error = conditionMessage)
stopifnot(identical(m1, m2)); cat("dup msg identical:", m1, "\n")
