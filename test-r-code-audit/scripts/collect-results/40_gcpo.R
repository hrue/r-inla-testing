## Benchmark: inla.collect.gcpo per-observation loop vs offset scan + vectorised gather
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/collect-results/common.R")
e <- load_repo()
p <- new.env(parent = e); sys.source(file.path(scratch, "proposed.R"), envir = p)
make_gcpo_dir <- function(n, gsize) {
  d <- file.path(scratch, "synth", sprintf("gcpo_%d_%d", n, gsize)); dg <- file.path(d, "gcpo")
  if (file.exists(file.path(dg, "gcpo.dat"))) return(d)
  dir.create(dg, recursive = TRUE, showWarnings = FALSE)
  writeLines("single", file.path(dg, "type.dat"))
  set.seed(n)
  nn <- pmax(0L, rpois(n, gsize)); nn[sample(n, 5)] <- 0L
  vals <- runif(n); vals[sample(n, 3)] <- NaN
  grp <- unlist(lapply(seq_len(n), function(i) c(nn[i], sample(n, nn[i]), runif(nn[i]))))
  writeBin(c(n, vals, runif(n), runif(n), rnorm(n), runif(n), grp), file.path(dg, "gcpo.dat"))
  d
}
gcpo_new <- function(results.dir, debug = FALSE) {
  sep <- .Platform$file.sep
  if (dir.exists(paste0(results.dir, sep, "gcpo"))) {
    type.cv <- readLines(paste0(results.dir, sep, "gcpo", sep, "type.dat"))[1]
    xx <- inla.read.binary.file(file = paste0(results.dir, sep, "gcpo", sep, "gcpo.dat"))
    n <- xx[1L]
    xx <- xx[-1L]
    values <- xx[1:n]
    values[is.nan(values)] <- NA
    pit.values <- xx[n + 1:n]
    pit.values[is.nan(pit.values)] <- NA
    kld <- xx[2 * n + 1:n]
    mean <- xx[3 * n + 1:n]
    sd <- xx[4 * n + 1:n]
    ## scalar scan for the group offsets only
    nn <- integer(n)
    start <- integer(n)
    offset <- 5 * n
    for (i in seq_len(n)) {
      k <- xx[offset + 1]
      nn[i] <- k
      start[i] <- offset + 2
      offset <- offset + 1 + 2 * k
    }
    f <- rep.int(seq_len(n), nn)
    attr(f, "levels") <- as.character(seq_len(n))
    class(f) <- "factor"
    ii <- sequence(nn, from = start)
    gg <- split.default(xx[ii], f)
    cor <- split.default(xx[ii + rep.int(nn, nn)], f)
    names(gg) <- names(cor) <- NULL
    gg[nn == 0L] <- list(NULL)
    cor[nn == 0L] <- list(NULL)
    groups <- .mapply(list, list(idx = gg, corr = cor), NULL)
  } else {
    values <- pit.values <- kld <- mean <- sd <- groups <- type.cv <- NULL
  }
  list(gcpo = values, pit = pit.values, kld = kld, mean = mean, sd = sd, groups = groups, type.cv = type.cv)
}
environment(gcpo_new) <- p
for (cfg in list(c(1e4, 20), c(1e5, 20), c(1e6, 5))) {
  d <- make_gcpo_dir(as.integer(cfg[1]), cfg[2])
  a <- e$inla.collect.gcpo(d); b <- gcpo_new(d)
  stopifnot(identical(a, b))
  fmt(sprintf("gcpo n=%d gsize=%d", as.integer(cfg[1]), cfg[2]), tm(e$inla.collect.gcpo(d), 3), tm(gcpo_new(d), 3))
}
## isolate: old loop but with the fixed reader
old_fixed_reader <- e$inla.collect.gcpo; environment(old_fixed_reader) <- p
for (cfg in list(c(1e5, 20), c(1e6, 5))) {
  d <- make_gcpo_dir(as.integer(cfg[1]), cfg[2])
  stopifnot(identical(old_fixed_reader(d), gcpo_new(d)))
  fmt(sprintf("loop only n=%d", as.integer(cfg[1])), tm(old_fixed_reader(d), 3), tm(gcpo_new(d), 3))
}
