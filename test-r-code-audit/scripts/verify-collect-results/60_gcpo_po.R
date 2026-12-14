################################################################################
#
# Findings gcpo-group-loop and po-read-twice
#
################################################################################

## ----- Configuration ----------------------------------------------------------
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/verify-collect-results/common.R")
e <- load_repo()
new_read <- compiler::cmpfun(function(file, silent = TRUE) {
  if (file.exists(file)) {
    len <- file.info(file)$size
    fp <- file(file, "rb"); on.exit(close(fp))
    xx <- readBin(fp, numeric(), n = len %/% 8)
    if (anyNA(xx)) xx[is.nan(xx)] <- NA
  } else xx <- NULL
  xx
})
tmp <- file.path(vdir, "tmp_gcpo"); dir.create(file.path(tmp, "gcpo"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(tmp, "po"), showWarnings = FALSE)
wr <- function(x, f) { con <- file(f, "wb"); writeBin(as.double(x), con); close(con) }

## Proposed group parser, as given in the finding
new_groups <- compiler::cmpfun(function(xx, n) {
  nn <- integer(n); start <- integer(n); offset <- 5 * n
  for (i in seq_len(n)) {
    k <- xx[offset + 1]; nn[i] <- k; start[i] <- offset + 2; offset <- offset + 1 + 2 * k
  }
  f <- rep.int(seq_len(n), nn); attr(f, "levels") <- as.character(seq_len(n)); class(f) <- "factor"
  ii <- rep.int(start - 1L, nn) + sequence(nn)
  gg <- split.default(xx[ii], f); cor <- split.default(xx[ii + rep.int(nn, nn)], f)
  names(gg) <- names(cor) <- NULL
  gg[nn == 0L] <- list(NULL); cor[nn == 0L] <- list(NULL)
  .mapply(list, list(idx = gg, corr = cor), NULL)
})
new_gcpo <- function(results.dir, debug = FALSE) {
  alldir <- dir(results.dir)
  if (length(grep("^gcpo$", alldir)) == 1L) {
    type.cv <- readLines(paste0(results.dir, .Platform$file.sep, "gcpo", .Platform$file.sep, "type.dat"))[1]
    xx <- inla.read.binary.file(file = paste0(results.dir, .Platform$file.sep, "gcpo", .Platform$file.sep, "gcpo.dat"))
    n <- xx[1L]; xx <- xx[-1L]
    values <- xx[1:n]; values[is.nan(values)] <- NA
    pit.values <- xx[n + 1:n]; pit.values[is.nan(pit.values)] <- NA
    kld <- xx[2 * n + 1:n]; mean <- xx[3 * n + 1:n]; sd <- xx[4 * n + 1:n]
    groups <- new_groups(xx, n)
  } else {
    values <- pit.values <- kld <- mean <- sd <- groups <- type.cv <- NULL
  }
  list(gcpo = values, pit = pit.values, kld = kld, mean = mean, sd = sd, groups = groups, type.cv = type.cv)
}
mk_gcpo <- function(n, lambda) {
  nn <- rpois(n, lambda); nn[sample.int(n, max(1, n %/% 50))] <- 0
  grp <- unlist(lapply(seq_len(n), function(i) c(nn[i], sort(sample.int(n, nn[i])), runif(nn[i]))))
  v <- runif(5 * n); v[sample.int(5 * n, min(10, 5 * n))] <- NaN
  w <- which(grp < 1 & grp > 0); if (length(w) > 5) grp[sample(w, 5)] <- NaN
  writeLines("joint", file.path(tmp, "gcpo/type.dat"))
  wr(c(n, v, grp), file.path(tmp, "gcpo/gcpo.dat"))
}

## ----- gcpo -------------------------------------------------------------------
set.seed(5)
e_old <- load_repo(); swap(e_old, "inla.read.binary.file", new_read)  # isolate the loop
e_new <- load_repo(); swap(e_new, "inla.read.binary.file", new_read); swap(e_new, "inla.collect.gcpo", new_gcpo)
for (s in list(c(1, 3), c(3, 0), c(1000, 5), c(1e5, 20), c(1e6, 5))) {
  mk_gcpo(s[1], s[2])
  a <- e_old$inla.collect.gcpo(tmp); b <- e_new$inla.collect.gcpo(tmp)
  t1 <- med(e_old$inla.collect.gcpo(tmp), 3); t2 <- med(e_new$inla.collect.gcpo(tmp), 3)
  cat(sprintf("gcpo n=%7d mean group %2d identical=%s old %.3f s new %.3f s ratio %.2fx\n",
    s[1], s[2], identical(a, b), t1, t2, t1 / t2))
}
## all-empty groups
writeLines("single", file.path(tmp, "gcpo/type.dat")); wr(c(4, runif(20), rep(0, 4)), file.path(tmp, "gcpo/gcpo.dat"))
cat("all-empty identical:", identical(e_old$inla.collect.gcpo(tmp), e_new$inla.collect.gcpo(tmp)), "\n")

## ----- po + waic --------------------------------------------------------------
new_po_waic <- compiler::cmpfun(function(fnm) {
  xx <- new_read(fnm); n <- xx[1L]; M <- matrix(xx[-1L], nrow = 3L)
  po.res <- rep(NA_real_, n); po2.res <- rep(NA_real_, n); idx <- M[1L, ] + 1L
  po.res[idx] <- M[2L, ]; po2.res[idx] <- M[3L, ]
  list(po = list(po = po.res),
       waic = list(waic = -2 * (sum(log(po.res), na.rm = TRUE) - sum(po2.res, na.rm = TRUE)),
                   p.eff = sum(po2.res, na.rm = TRUE), local.waic = -2 * (log(po.res) - po2.res), local.p.eff = po2.res))
})
for (n in c(10, 1e5, 1e6)) {
  ## C writes only the observed indices: drop 5% (NA y) to exercise the NA fill
  keep <- sort(sample.int(n, ceiling(0.95 * n)))
  M <- rbind(keep - 1, runif(length(keep)), runif(length(keep))); M[2, sample.int(length(keep), 3)] <- NaN
  wr(c(n, M), file.path(tmp, "po/po.dat"))
  a <- list(po = e_old$inla.collect.po(tmp), waic = e_old$inla.collect.waic(tmp))
  b <- new_po_waic(file.path(tmp, "po/po.dat"))
  t1 <- med({e_old$inla.collect.po(tmp); e_old$inla.collect.waic(tmp)}, 5); t2 <- med(new_po_waic(file.path(tmp, "po/po.dat")), 5)
  cat(sprintf("po+waic n=%7d identical=%s old %.4f s new %.4f s ratio %.2fx\n", n, identical(a, b), t1, t2, t1 / t2))
}
## On the real fit B (waic = TRUE)
a <- list(po = e_old$inla.collect.po(rdB), waic = e_old$inla.collect.waic(rdB))
b <- new_po_waic(file.path(rdB, "po/po.dat"))
cat("fitB po+waic identical:", identical(a, b), sprintf(" old %.4f s new %.4f s\n",
  med({e_old$inla.collect.po(rdB); e_old$inla.collect.waic(rdB)}, 5), med(new_po_waic(file.path(rdB, "po/po.dat")), 5)))
e_rep <- load_repo()
cat(sprintf("fitB po+waic with repo reader: %.4f s\n", med({e_rep$inla.collect.po(rdB); e_rep$inla.collect.waic(rdB)}, 5)))
