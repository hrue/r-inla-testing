source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/verify-stack-spde/common.R")
eo <- src_env("group.R")
en <- src_env("group.R")
src <- deparse(eo$inla.group)
## Patch the core: replace loop+sapply by split/vapply
txt <- paste(readLines(file.path(repo, "group.R")), collapse = "\n")
old_block <- "        nlev <- nlevels(a)
        idx <- as.numeric(a)
        xx <- list()
        for (i in 1:nlev) {
            xx[[i]] <- x[which(idx == i)]
        }"
new_block <- "        if (idx.only) return(as.numeric(a))
        values <- vapply(split(x, a), function(xx) if (length(xx) > 0) median(xx) else NA_real_, 0.0, USE.NAMES = FALSE)
        return(as.numeric(values[as.integer(a)]))"
stopifnot(grepl(old_block, txt, fixed = TRUE))
txt2 <- sub(old_block, new_block, txt, fixed = TRUE)
tf <- tempfile(fileext = ".R"); writeLines(txt2, tf)
en <- new.env(parent = asNamespace("INLA")); sys.source(tf, envir = en)
set.seed(1)
cases <- list(
  dbl = rnorm(1e4), dblNA = { z <- rnorm(1e4); z[sample(1e4, 100)] <- NA; z },
  int_gaps = c(1L, 2L, 3L, 100L, 101L, 50L, 50L), int = sample(1:1000, 5000, TRUE), small = c(1, 2), single = 5,
  ties = rep(c(1, 2), 50))
ok <- TRUE
for (nm in names(cases)) for (m in c("cut", "quantile")) for (k in c(1, 2, 7, 25, 100)) for (io in c(FALSE, TRUE)) {
  a <- try(eo$inla.group(cases[[nm]], n = k, method = m, idx.only = io), silent = TRUE)
  b <- try(en$inla.group(cases[[nm]], n = k, method = m, idx.only = io), silent = TRUE)
  if (!identical(a, b)) { ok <- FALSE; cat("DIFF", nm, m, k, io, "\n"); print(head(a)); print(head(b)) }
}
cat("all identical:", ok, "\n")
for (N in c(1e5, 1e6)) {
  x <- rnorm(N); x[sample(N, N / 100)] <- NA
  for (k in c(25, 100)) for (m in c("cut", "quantile")) {
    to <- mtime(function() eo$inla.group(x, n = k, method = m), 3); tn <- mtime(function() en$inla.group(x, n = k, method = m), 3)
    cat(sprintf("N=%g n=%d %-8s old %.0f ms new %.0f ms (%.1fx)\n", N, k, m, 1e3 * to, 1e3 * tn, to / tn))
  }
}
