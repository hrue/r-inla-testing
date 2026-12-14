source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/antipattern-sweep/load_repo.R")
e <- load_repo()
compile_env(e)
ns <- asNamespace("INLA")
cat("installed lincomb.section identical body to repo:", identical(deparse(body(ns$inla.lincomb.section)), deparse(body(e$inla.lincomb.section))), "\n")
cat("installed make.lincombs identical body to repo:", identical(deparse(body(ns$inla.make.lincombs)), deparse(body(e$inla.make.lincombs))), "\n")
## ----- Proposed make.lincombs (row index) -----
p <- new.env(parent = e)
src <- deparse(e$inla.make.lincombs)
mk <- e$inla.make.lincombs
b <- body(mk)
## construct proposed by editing source text
txt <- paste(deparse(mk, width.cutoff = 500), collapse = "\n")
txt <- sub("values[[k]] <- inla.as.dgTMatrix(values[[k]])",
  "values[[k]] <- inla.as.dgTMatrix(values[[k]]); AA <- values[[k]]; ord <- order(AA@i, method = \"radix\"); cnt <- tabulate(AA@i + 1L, nbins = AA@Dim[1L]); row.index[[k]] <- list(ord = ord, cnt = cnt, start = cumsum(c(0L, cnt))[seq_len(AA@Dim[1L])])", txt, fixed = TRUE)
txt <- sub("values <- list()", "values <- list(); row.index <- list()", txt, fixed = TRUE)
txt <- sub("row <- inla.sparse.get(values[[k]], row = idx)\n", "", txt, fixed = TRUE)
txt <- sub("ff.arg <- list(list(idx = row$j, weight = row$values))",
  "ri <- row.index[[k]]; ii <- ri$ord[ri$start[idx] + seq_len(ri$cnt[idx])]; ff.arg <- list(list(idx = values[[k]]@j[ii] + 1, weight = values[[k]]@x[ii]))", txt, fixed = TRUE)
p$inla.make.lincombs <- compiler::cmpfun(eval(parse(text = txt), envir = e))
stopifnot(grepl("row.index", paste(deparse(p$inla.make.lincombs), collapse = "")))

make_A <- function(nr, nc, k = 3, empty_rows = 0) {
  set.seed(nr)
  i <- rep(seq_len(nr), each = k); j <- sample.int(nc, nr * k, TRUE)
  A <- sparseMatrix(i = i, j = j, x = runif(nr * k), dims = c(nr, nc))
  if (empty_rows > 0) A[sample(nr, empty_rows), ] <- 0
  A
}
## Correctness incl. empty rows, NA in vector, explicit zero, dgC/dgT/dense
A <- make_A(500, 300, empty_rows = 20)
x1 <- rnorm(500); x1[3] <- NA
B <- as.matrix(make_A(500, 10))
f_old <- function(...) e$inla.make.lincombs(...)
f_new <- function(...) p$inla.make.lincombs(...)
stopifnot(identical(f_old(spatial = A, x1 = x1), f_new(spatial = A, x1 = x1)))
stopifnot(identical(f_old(spatial = as(A, "TsparseMatrix"), dense = B), f_new(spatial = as(A, "TsparseMatrix"), dense = B)))
At <- as(A, "TsparseMatrix"); At@x[1:5] <- 0  # explicit zeros stay? as.dgTMatrix drops
stopifnot(identical(f_old(a = At), f_new(a = At)))
A1 <- make_A(1, 10); stopifnot(identical(f_old(a = A1), f_new(a = A1)))
cat("make.lincombs identical: OK\n")
for (nr in c(5000, 20000, 40000)) {
  A <- make_A(nr, 5000); x <- rnorm(nr)
  t1 <- system.time(l1 <- f_old(spatial = A, x1 = x))[[3]]
  t2 <- system.time(l2 <- f_new(spatial = A, x1 = x))[[3]]
  stopifnot(identical(l1, l2))
  cat(sprintf("make.lincombs nr=%d: old %.3f s new %.3f s ratio %.1f\n", nr, t1, t2, t1 / t2))
}

## ----- Proposed lincomb.section -----
p$inla.lincomb.section <- function(file, data.dir, contr, lincomb) {
  if (!is.null(lincomb)) {
    fnm <- inla.tempfile(tmpdir = data.dir)
    file.create(fnm)
    fp.binary <- file(fnm, "wb")
    on.exit(close(fp.binary))
    nlc <- length(lincomb)
    if (nlc == 0L) return(invisible())
    numlen <- inla.numlen(nlc)
    nams <- names(lincomb)
    if (is.null(nams)) nams <- rep(NA_character_, nlc)
    use.num <- is.na(nams) | nams == ""
    secnames <- character(nlc)
    secnames[use.num] <- paste0("lincomb.", inla.num(which(use.num), width = numlen))
    secnames[!use.num] <- paste0("lincomb.", nams[!use.num])
    dup <- which(duplicated(secnames))
    if (length(dup)) stop(paste0("Duplicated name [", secnames[dup[1L]], "] in 'lincomb'; need unique names or NA or ''."))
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
        if (length(idx) == 0 || length(weight) == 0) stop(paste("lincomb", secnames[i], "has only zero entries. This is not allowed"))
        stopifnot(length(idx) == length(weight))
        writeBin(as.integer(nchar(lc.j.name)), fp.binary)
        writeBin(as.character(lc.j.name), fp.binary)
        writeBin(as.integer(length(idx)), fp.binary)
        writeBin(as.integer(idx), fp.binary)
        writeBin(as.double(weight), fp.binary)
      }
    }
    fnm.new <- gsub(data.dir, "$inladatadir", fnm, fixed = TRUE)
    vline <- if (is.null(contr$verbose)) "" else if (contr$verbose) "verbose  = 1\n" else "verbose  = 0\n"
    txt <- paste0("\n!", gsub("[$]", "|S|", inla.trim(secnames)), "!\n", "type = lincomb\n",
      "lincomb.order =  ", seq_len(nlc), " \n", vline, "file.offset = ", offsets, "\n",
      "filename =  ", fnm.new, " \n", "\n")
    cat(txt, sep = "", file = file, append = TRUE)
  }
}
environment(p$inla.lincomb.section) <- p
p$inla.lincomb.section <- compiler::cmpfun(p$inla.lincomb.section)
run_section <- function(env, lc, verbose = NULL) {
  dd <- tempfile(); dir.create(dd); f <- file.path(dd, "Model.ini"); file.create(f)
  set.seed(99)  # tempfile name random: normalise
  t <- system.time(env$inla.lincomb.section(f, dd, list(verbose = verbose), lc))[[3]]
  ini <- readLines(f); bfile <- list.files(dd, full.names = TRUE); bfile <- bfile[basename(bfile) != "Model.ini"]
  ini <- sub("filename =  .*", "filename = X", ini)
  list(t = t, ini = ini, bin = unname(tools::md5sum(bfile)))
}
lc <- f_old(spatial = make_A(300, 100), x1 = rnorm(300))
for (vb in list(NULL, TRUE, FALSE)) {
  a <- run_section(e, lc, vb); b <- run_section(p, lc, vb)
  stopifnot(identical(a$ini, b$ini), identical(a$bin, b$bin))
}
lcn <- lc[1:6]; names(lcn) <- c("a$b$c", " sp ace ", NA, "", "x", "y y")
a <- run_section(e, lcn); b <- run_section(p, lcn); stopifnot(identical(a$ini, b$ini), identical(a$bin, b$bin))
lcu <- lc[1:5]; names(lcu) <- NULL
a <- run_section(e, lcu); b <- run_section(p, lcu); stopifnot(identical(a$ini, b$ini), identical(a$bin, b$bin))
## lincomb via inla.make.lincomb (single) with idx NULL weight 1, and NAs
l2 <- c(e$inla.make.lincomb(x = 1), e$inla.make.lincomb(x = 2, u = c(NA, 1, 2)))
names(l2) <- c("one", "two")
a <- run_section(e, l2); b <- run_section(p, l2); stopifnot(identical(a$ini, b$ini), identical(a$bin, b$bin))
## empty list
a <- run_section(e, list()); b <- run_section(p, list()); cat("empty list ini identical:", identical(a$ini, b$ini), " old ini lines:", length(a$ini), "\n")
## duplicate names
lcd <- lc[1:4]; names(lcd) <- c("a", "b", "a", "c")
m1 <- tryCatch(run_section(e, lcd), error = conditionMessage); m2 <- tryCatch(run_section(p, lcd), error = conditionMessage)
cat("dup msg identical:", identical(m1, m2), m1, "\n")
## numeric name collision: name "lincomb.2"? e.g. names c(NA, "2") -> lincomb.2 vs lincomb.2? numlen width
lcc <- lc[1:3]; names(lcc) <- c(NA, "1", NA)
m1 <- tryCatch(run_section(e, lcc)$ini, error = conditionMessage); m2 <- tryCatch(run_section(p, lcc)$ini, error = conditionMessage)
cat("collision identical:", identical(m1, m2), "\n")
for (nr in c(2000, 10000)) {
  lc <- f_new(spatial = make_A(nr, 5000), x1 = rnorm(nr))
  a <- run_section(e, lc); b <- run_section(p, lc)
  stopifnot(identical(a$ini, b$ini), identical(a$bin, b$bin))
  cat(sprintf("lincomb.section n=%d: old %.3f s new %.3f s ratio %.1f\n", nr, a$t, b$t, a$t / b$t))
}
