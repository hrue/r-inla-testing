source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/antipattern-sweep/bench_lincomb.R", echo = FALSE)
## ----- Proposed v3: binary loop + one vectorised text write -----------------
p$inla.lincomb.section <- function(file, data.dir, contr, lincomb) {
    if (!is.null(lincomb)) {
        fnm <- inla.tempfile(tmpdir = data.dir)
        file.create(fnm)
        fp.binary <- file(fnm, "wb")
        on.exit(close(fp.binary))
        nlc <- length(lincomb)
        numlen <- inla.numlen(nlc)
        nams <- names(lincomb)
        if (is.null(nams)) nams <- rep(NA_character_, nlc)
        use.num <- is.na(nams) | nams == ""
        secnames <- character(nlc)
        secnames[use.num] <- paste("lincomb.", inla.num(which(use.num), width = numlen), sep = "")
        secnames[!use.num] <- paste("lincomb.", nams[!use.num], sep = "")
        dup <- which(duplicated(secnames))
        if (length(dup) > 0L) {
            stop(paste("Duplicated name [", secnames[dup[1L]], "] in 'lincomb'; need unique names or NA or ''.", sep = ""))
        }
        offsets <- integer(nlc)
        for (i in seq_len(nlc)) {
            lc <- lincomb[[i]]
            offsets[i] <- as.integer(seek(fp.binary, where = NA))
            writeBin(as.integer(length(lc)), fp.binary)
            for (j in seq_along(lc)) {
                lc.j.name <- as.character(names(lc[[j]]))
                lc.j <- lc[[j]][[1]]
                if (is.null(lc.j$idx) && length(lc.j$weight) == 1) lc.j$idx <- 1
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
        fnm.new <- gsub(data.dir, "$inladatadir", fnm, fixed = TRUE)
        verbose <- if (is.null(contr$verbose)) NULL else if (contr$verbose) "verbose  = 1\n" else "verbose  = 0\n"
        txt <- paste0(
            "\n", "!", gsub("[$]", "|S|", inla.trim(secnames)), "!", "\n",
            "type = lincomb\n",
            "lincomb.order =  ", seq_len(nlc), " \n",
            if (is.null(verbose)) "" else verbose,
            "file.offset = ", offsets, "\n",
            "filename =  ", fnm.new, " \n",
            "\n")
        cat(txt, sep = "", file = file, append = TRUE)
    }
}
environment(p$inla.lincomb.section) <- p
p$inla.lincomb.section <- compiler::cmpfun(p$inla.lincomb.section)
res3 <- data.frame()
for (nr in c(2000, 5000, 20000)) {
  A <- make_A(nr, 5000); set.seed(7); lc1 <- p$inla.make.lincombs(spatial = A, x1 = rnorm(nr))
  s1 <- run_section(e, lc1); s2 <- run_section(p, lc1)
  stopifnot(identical(s1$ini, s2$ini), identical(s1$bin, s2$bin))
  for (vb in list(TRUE, NULL)) {  # verbose variants
    dd1 <- tempfile(); dir.create(dd1); f1 <- file.path(dd1, "M"); file.create(f1)
    dd2 <- tempfile(); dir.create(dd2); f2 <- file.path(dd2, "M"); file.create(f2)
    e$inla.lincomb.section(f1, dd1, list(verbose = vb), lc1[1:50]); p$inla.lincomb.section(f2, dd2, list(verbose = vb), lc1[1:50])
    stopifnot(identical(sub("filename = .*", "", readLines(f1)), sub("filename = .*", "", readLines(f2))))
  }
  res3 <- rbind(res3, data.frame(n_lincomb = nr, section_cur = s1$t, section_v3 = s2$t, speedup = s1$t / s2$t))
}
print(res3)
## names with $ and spaces
lcn <- lc1[1:4]; names(lcn) <- c("a$b", " c ", NA, "")
s1 <- run_section(e, lcn); s2 <- run_section(p, lcn); stopifnot(identical(s1$ini, s2$ini), identical(s1$bin, s2$bin))
cat("special names identical\n")
