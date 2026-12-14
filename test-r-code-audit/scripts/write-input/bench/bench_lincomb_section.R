## Benchmark: inla.lincomb.section, current (repo) vs buffered ini writing
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/write-input/common.R")
e <- load_repo(c("utils.R", "sections.R"))

## ----- Proposed version ------------------------------------------------------
e$inla.lincomb.section.new <- function(file, data.dir, contr, lincomb) {
    if (is.null(lincomb)) {
        return(invisible())
    }
    fnm <- inla.tempfile(tmpdir = data.dir)
    file.create(fnm)
    fp.binary <- file(fnm, "wb")
    on.exit(close(fp.binary))

    nlc <- length(lincomb)
    numlen <- inla.numlen(nlc)
    nams <- names(lincomb)
    if (is.null(nams)) {
        nams <- rep(NA_character_, nlc)
    }
    use.num <- is.na(nams) | nams == ""
    secnames <- character(nlc)
    secnames[use.num] <- paste0("lincomb.", inla.num(which(use.num), width = numlen))
    secnames[!use.num] <- paste0("lincomb.", nams[!use.num])
    first.dup <- which(duplicated(secnames))[1L]

    ## vectorised inla.secsep(): gsub("[$]", "|S|", .) is idempotent, so one pass
    ## is the same as the repeat-loop in inla.namefix()
    secseps <- paste0("!", gsub("[$]", "|S|", inla.trim(secnames)), "!")
    verbose.line <- if (is.null(contr$verbose)) "" else if (contr$verbose) "verbose  = 1\n" else "verbose  = 0\n"
    fnm.new <- gsub(data.dir, "$inladatadir", fnm, fixed = TRUE)
    offsets <- integer(nlc)

    for (i in seq_len(nlc)) {
        if (!is.na(first.dup) && i == first.dup) {
            stop(paste("Duplicated name [", secnames[i], "] in 'lincomb'; need unique names or NA or ''.", sep = ""))
        }
        lc <- lincomb[[i]]
        offsets[i] <- as.integer(seek(fp.binary, where = NA))
        writeBin(as.integer(length(lc)), fp.binary)
        for (j in seq_along(lc)) {
            lc.j.name <- as.character(names(lc[[j]]))
            lc.j <- lc[[j]][[1]]
            if (is.null(lc.j$idx) && length(lc.j$weight) == 1) {
                lc.j$idx <- 1
            }
            idx <- lc.j$idx[!is.na(lc.j$idx)]
            weight <- lc.j$weight[!is.na(lc.j$weight)]
            if (length(idx) == 0 || length(weight) == 0) {
                stop(paste("lincomb", secnames[i], "has only zero entries. This is not allowed"))
            }
            stopifnot(length(idx) == length(weight))
            writeBin(as.integer(nchar(lc.j.name)), fp.binary)
            writeBin(as.character(lc.j.name), fp.binary)
            writeBin(as.integer(length(idx)), fp.binary)
            writeBin(as.integer(idx), fp.binary)
            writeBin(as.double(weight), fp.binary)
        }
    }
    ## one write for the whole ini block instead of 7-8 open/append/close per lincomb
    cat(paste0("\n", secseps, "\n",
               "type = lincomb\n",
               "lincomb.order =  ", seq_len(nlc), " \n",
               verbose.line,
               "file.offset = ", offsets, "\n",
               "filename =  ", fnm.new, " \n",
               "\n"),
        sep = "", file = file, append = TRUE)
    invisible()
}
environment(e$inla.lincomb.section.new) <- e

run_one <- function(fun, lc, contr) {
    dd <- tempfile("lcbench", tmpdir = wd_root); dir.create(dd)
    ini <- file.path(dd, "Model.ini"); file.create(ini)
    t <- system.time(fun(file = ini, data.dir = dd, contr = contr, lincomb = lc))[["elapsed"]]
    bin <- setdiff(list.files(dd, full.names = TRUE), ini)
    txt <- gsub(basename(bin), "BIN", readLines(ini), fixed = TRUE)
    raw <- readBin(bin, "raw", file.info(bin)$size)
    unlink(dd, recursive = TRUE)
    list(t = t, txt = txt, raw = raw)
}

set.seed(1)
contr <- list(verbose = FALSE)
for (nlc in c(1000, 5000, 20000)) {
  W <- matrix(runif(nlc * 50), nlc, 50); W[W < 0.8] <- 0
  lc <- inla.make.lincombs(t = W, x1 = rep(1, nlc))
  ## some named, some unnamed lincombs
  names(lc)[seq(1, nlc, by = 7)] <- ""
  a <- run_one(e$inla.lincomb.section, lc, contr)
  b <- run_one(e$inla.lincomb.section.new, lc, contr)
  stopifnot(identical(a$txt, b$txt), identical(a$raw, b$raw))
  cat(sprintf("nlc=%6d  current %.3f s   proposed %.3f s   speed-up x%.1f  (ini lines identical: %s, binary identical: %s)\n",
              nlc, a$t, b$t, a$t / b$t, identical(a$txt, b$txt), identical(a$raw, b$raw)))
}
## contr$verbose = NULL and TRUE paths, and unnamed list
lc <- inla.make.lincombs(t = diag(30)); names(lc) <- NULL
for (v in list(NULL, TRUE)) {
  a <- run_one(e$inla.lincomb.section, lc, list(verbose = v))
  b <- run_one(e$inla.lincomb.section.new, lc, list(verbose = v))
  stopifnot(identical(a$txt, b$txt), identical(a$raw, b$raw))
}
## duplicated names give the same error
lc <- c(inla.make.lincomb(a = 1), inla.make.lincomb(a = 2))
ea <- tryCatch(run_one(e$inla.lincomb.section, lc, contr), error = conditionMessage)
eb <- tryCatch(run_one(e$inla.lincomb.section.new, lc, contr), error = conditionMessage)
stopifnot(identical(ea, eb)); cat("duplicate-name error identical:", ea, "\n")
