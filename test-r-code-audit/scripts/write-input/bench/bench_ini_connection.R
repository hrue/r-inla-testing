## Benchmark: writing Model.ini with cat(file = path, append = TRUE) per line
## (current) vs one open connection for the whole ini file (proposed).
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/write-input/common.R")

## ----- Micro benchmark: N lines ----------------------------------------------
for (N in c(400, 1500, 10000)) {
  f1 <- tempfile(tmpdir = wd_root); f2 <- tempfile(tmpdir = wd_root)
  t1 <- system.time({ cat("", file = f1); for (i in 1:N) cat("key", i, " = ", i * 0.5, "\n", file = f1, append = TRUE, sep = " ") })[["elapsed"]]
  t2 <- system.time({ con <- file(f2, "w"); for (i in 1:N) cat("key", i, " = ", i * 0.5, "\n", file = con, append = TRUE, sep = " "); close(con) })[["elapsed"]]
  stopifnot(identical(readLines(f1), readLines(f2)))
  cat(sprintf("N=%5d lines: cat-append %.3f s (%.0f us/line)  connection %.3f s (%.1f us/line)  x%.0f\n",
              N, t1, 1e6 * t1 / N, t2, 1e6 * t2 / N, t1 / t2))
  unlink(c(f1, f2))
}

## ----- End-to-end: inla() pre phase with a cat() shim that routes Model.ini to one connection
e <- load_repo()
shim <- new.env()
e$cat <- function(..., file = "", sep = " ", fill = FALSE, labels = NULL, append = FALSE) {
  if (is.character(file) && length(file) == 1L && endsWith(file, "/Model.ini")) {
    if (!append || is.null(shim$con)) {
      if (!is.null(shim$con)) close(shim$con)
      shim$con <- base::file(file, "w")
    }
    base::cat(..., file = shim$con, sep = sep, fill = fill, labels = labels)
  } else {
    base::cat(..., file = file, sep = sep, fill = fill, labels = labels, append = append)
  }
}
e0 <- load_repo()  ## unmodified

normalise <- function(x) {
  x <- gsub("file[0-9a-f]+", "FILE", x)
  x <- gsub("/m[0-9a-f]+/", "/WD/", x)
  x[!grepl("^###", x)]
}
run <- function(env, form, dat, ...) {
  wd <- fresh_wd()
  t <- system.time({
    env$inla(form, data = dat, inla.call = "", working.directory = wd, keep = TRUE, ...)
    if (!is.null(shim$con)) { close(shim$con); shim$con <- NULL }
  })[["elapsed"]]
  ini <- normalise(readLines(file.path(wd, "inla.model", "Model.ini")))
  unlink(wd, recursive = TRUE)
  list(t = t, ini = ini)
}
set.seed(1)
n <- 1e4
for (nf in c(5, 60)) {
  dat <- data.frame(y = rnorm(n), x1 = rnorm(n))
  for (k in 1:nf) dat[[paste0("g", k)]] <- sample(200, n, TRUE)
  form <- as.formula(paste("y ~ x1 +", paste0("f(g", 1:nf, ", model = 'iid')", collapse = " + ")))
  invisible(run(e0, form, dat)); invisible(run(e, form, dat))  # warm up / JIT
  a <- b <- numeric(3)
  for (r in 1:3) { ra <- run(e0, form, dat); rb <- run(e, form, dat); a[r] <- ra$t; b[r] <- rb$t }
  stopifnot(identical(ra$ini, rb$ini))
  cat(sprintf("nf=%2d f() terms (%d ini lines): current median %.3f s, one-connection median %.3f s, saved %.3f s\n",
              nf, length(ra$ini), median(a), median(b), median(a) - median(b)))
}
