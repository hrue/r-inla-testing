## Benchmark: writing control.gcpo$groups (sections.R:1508-1559). Current: three
## passes over all groups with unique(sort()) per group and two writeBin() per
## group. Proposed: one vectorised pass and a single writeBin().
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/write-input/common.R")

write_cur <- function(gcpo, file.groups) {
    fp.binary <- file(file.groups, "wb")
    len <- length(gcpo$groups)
    for(i in seq_len(len)) {
        if (is.list(gcpo$groups[[i]]) && all(names(gcpo$groups[[1]]) == c("idx", "corr"))) {
            gcpo$groups[[i]] <- unique(sort(gcpo$groups[[i]]$idx))
        } else {
            if (length(gcpo$groups[[i]]) > 0) {
                gcpo$groups[[i]] <- unique(sort(gcpo$groups[[i]]))
            }
        }
    }
    total.len <- len
    for(i in seq_len(len)) {
        g <- gcpo$groups[[i]]
        if (length(g) > 0) {
            g <- unique(c(i, g))
            total.len <- total.len + length(g)
        }
    }
    writeBin(as.integer(len), fp.binary)
    writeBin(as.integer(total.len), fp.binary)
    for(i in seq_len(len)) {
        g <- gcpo$groups[[i]]
        len.g <- length(g)
        if (len.g == 0) {
            writeBin(as.integer(len.g), fp.binary)
        } else {
            g <- unique(sort(c(i, g)))
            writeBin(as.integer(length(g)), fp.binary)
            writeBin(as.integer(g - 1), fp.binary)
        }
    }
    close(fp.binary)
}
write_new <- function(gcpo, file.groups) {
    grp <- gcpo$groups
    len <- length(grp)
    first.lc <- all(names(grp[[1]]) == c("idx", "corr"))     # loop-invariant in the original
    x <- if (first.lc) lapply(grp, function(g) if (is.list(g)) g$idx else g) else grp
    gid <- rep.int(seq_len(len), lengths(x))
    v <- unlist(x, use.names = FALSE)
    ok <- !is.na(v)                                           # sort() drops NA/NaN
    gid <- gid[ok]; v <- v[ok]
    nonempty <- which(tabulate(gid, nbins = len) > 0L)
    gid <- c(gid, nonempty); v <- c(v, nonempty)              # add 'i' to non-empty groups
    o <- order(gid, v)
    gid <- gid[o]; v <- v[o]
    m <- length(v)
    keep <- c(TRUE, gid[-1L] != gid[-m] | v[-1L] != v[-m])    # unique() within group
    gid <- gid[keep]; v <- v[keep]
    cnt <- tabulate(gid, nbins = len)
    blk <- 1L + cnt
    start <- cumsum(c(1L, blk[-len]))
    out <- integer(sum(blk))
    out[start] <- cnt
    is.val <- rep(TRUE, length(out)); is.val[start] <- FALSE
    out[is.val] <- as.integer(v - 1)
    fp.binary <- file(file.groups, "wb")
    writeBin(as.integer(c(len, len + sum(cnt))), fp.binary)
    writeBin(out, fp.binary)
    close(fp.binary)
}
set.seed(1)
for (n in c(1e4, 1e5)) {
  ## format of r$gcpo$groups: list(idx = ..., corr = ...) per data point
  grp <- lapply(seq_len(n), function(i) { k <- sample(5:30, 1); idx <- unique(c(i, sample(n, k))); list(idx = idx, corr = runif(length(idx))) })
  grp[[3]]$idx <- integer(0)
  ## plain integer-vector format with some empty / NA groups
  grp2 <- lapply(grp, function(g) g$idx); grp2[[5]] <- integer(0); grp2[[7]] <- c(NA, 4, 4, 9)
  for (G in list(list(groups = grp), list(groups = grp2))) {
    f0 <- tempfile(tmpdir = wd_root); f1 <- tempfile(tmpdir = wd_root)
    t0 <- system.time(write_cur(G, f0))[["elapsed"]]
    t1 <- system.time(write_new(G, f1))[["elapsed"]]
    b0 <- readBin(f0, "raw", file.info(f0)$size); b1 <- readBin(f1, "raw", file.info(f1)$size)
    stopifnot(identical(b0, b1))
    cat(sprintf("gcpo groups n=%.0e (%s): current %.3f s, vectorised %.3f s, x%.0f, file byte-identical\n",
                n, if (is.list(G$groups[[1]])) "list(idx,corr)" else "integer vectors", t0, t1, t0 / t1))
    unlink(c(f0, f1))
  }
}
