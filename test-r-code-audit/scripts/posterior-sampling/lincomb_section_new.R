################################################################################
#
# Proposed inla.lincomb.section() (R/sections.R). Same ini text and binary
# file as the repository version. The ini text is built in memory and written
# with one cat() call, instead of 7 cat(file = , append = TRUE) calls (each
# opening and closing the ini file) per lincomb. The duplicated-name check uses
# duplicated() once instead of a growing vector and %in% per lincomb.
#
################################################################################

`inla.lincomb.section` <- function(file, data.dir, contr, lincomb) {
    if (!is.null(lincomb)) {
        fnm <- inla.tempfile(tmpdir = data.dir)
        file.create(fnm)
        fp.binary <- file(fnm, "wb")
        stopifnot(!is.null(fnm))
        stopifnot(!is.null(fp.binary))

        numlen <- inla.numlen(length(lincomb))
        nams <- names(lincomb)
        secnames <- character(length(lincomb))
        for (i in seq_along(lincomb)) {
            nam <- nams[i]
            if (is.null(nam) || is.na(nam) || nam == "") {
                secnames[i] <- paste("lincomb.", inla.num(i, width = numlen), sep = "")
            } else {
                secnames[i] <- paste("lincomb.", nam[1], sep = "")
            }
        }
        dup <- which(duplicated(secnames))
        if (length(dup) > 0L) {
            stop(paste("Duplicated name [", secnames[dup[1L]], "] in 'lincomb'; need unique names or NA or ''.",
                sep = ""
            ))
        }

        verbose.line <- if (is.null(contr$verbose)) {
            ""
        } else if (contr$verbose) {
            "verbose  = 1\n"
        } else {
            "verbose  = 0\n"
        }
        fnm.new <- gsub(data.dir, "$inladatadir", fnm, fixed = TRUE)
        txt <- character(length(lincomb))

        for (i in seq_along(lincomb)) {
            secname <- secnames[i]
            lc <- lincomb[[i]]
            txt[i] <- paste0(
                "\n", inla.secsep(secname), "\n",
                "type = lincomb\n",
                "lincomb.order =  ", i, " \n",
                verbose.line,
                "file.offset = ", as.integer(seek(fp.binary, where = NA)), "\n"
            )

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
                    stop(paste("lincomb", secname, "has only zero entries. This is not allowed"))
                }
                stopifnot(length(idx) == length(weight))
                writeBin(as.integer(nchar(lc.j.name)), fp.binary)
                writeBin(as.character(lc.j.name), fp.binary)
                writeBin(as.integer(length(idx)), fp.binary)
                writeBin(as.integer(idx), fp.binary)
                writeBin(as.double(weight), fp.binary)
            }
            txt[i] <- paste0(txt[i], "filename =  ", fnm.new, " \n", "\n")
        }
        cat(txt, sep = "", file = file, append = TRUE)
        close(fp.binary)
    }
}
