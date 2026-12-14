## Benchmark: inla.getOption() spawns a shell via parallel::detectCores() on every
## call (macOS/Linux). Compare inla() pre phase with the current options.R vs a
## version that caches the core count once per session.
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/write-input/common.R")
files <- c("create.data.file.R", "sections.R", "fmesher-io.R", "utils.R", "sm.R", "inla.call.R", "inla.R", "options.R")
e0 <- load_repo(files)
e1 <- load_repo(files)

## ----- Proposed: cache detectCores() in the package environment -------------
e1$inla.getOption.default <- function() {
    envir <- inla.get.inlaEnv()
    nt <- envir$.default.num.threads
    if (is.null(nt)) {
        nt <- max(1, min(16, parallel::detectCores(all.tests = TRUE, logical = FALSE)))
        assign(".default.num.threads", nt, envir = envir)
    }
    body0 <- NULL
    list(inla.arg = NULL, num.threads = paste0(nt, ":1"), blas.num.threads = 0, smtp = "default",
         safe = TRUE, keep = FALSE, verbose = FALSE, save.memory = FALSE, internal.opt = TRUE,
         working.directory = NULL, silent = TRUE, debug = FALSE, show.warning.graph.file = TRUE,
         scale.model.default = FALSE, short.summary = FALSE, inla.timeout = 0, inla.mode = "compact",
         malloc.lib = "mi", fmesher.evolution = 2L, fmesher.evolution.warn = TRUE,
         fmesher.evolution.verbosity = "default", INLAjoint.features = FALSE, numa = FALSE,
         disable.values.warning = FALSE)
}
environment(e1$inla.getOption.default) <- e1
stopifnot(identical(e0$inla.getOption.default(), e1$inla.getOption.default()))
stopifnot(identical(e0$inla.getOption(), e1$inla.getOption()))

cat("inla.getOption('smtp') per call: current",
    round(1e3 * system.time(for (i in 1:50) e0$inla.getOption("smtp"))[["elapsed"]] / 50, 3), "ms, cached",
    round(1e3 * system.time(for (i in 1:50) e1$inla.getOption("smtp"))[["elapsed"]] / 50, 3), "ms\n")

run <- function(env, form, dat) {
  wd <- fresh_wd()
  t <- system.time(env$inla(form, data = dat, inla.call = "", working.directory = wd, keep = TRUE))[["elapsed"]]
  unlink(wd, recursive = TRUE); t
}
set.seed(1); n <- 1e4
for (nf in c(2, 20, 60)) {
  dat <- data.frame(y = rnorm(n), x1 = rnorm(n))
  for (k in 1:nf) dat[[paste0("g", k)]] <- sample(200, n, TRUE)
  form <- as.formula(paste("y ~ x1 +", paste0("f(g", 1:nf, ", model = 'rw1')", collapse = " + ")))
  run(e0, form, dat); run(e1, form, dat)
  a <- replicate(3, run(e0, form, dat)); b <- replicate(3, run(e1, form, dat))
  cat(sprintf("nf=%2d rw1 terms: pre current %.3f s, cached %.3f s, x%.2f (saved %.3f s)\n",
              nf, median(a), median(b), median(a) / median(b), median(a) - median(b)))
}

## ----- Same, but patching the namespace so f()/ctrl_update() also use the cache
cat("--- namespace patched (affects INLA::f, ctrl_* too) ---\n")
res0 <- list()
for (nf in c(2, 20, 60)) {
  dat <- data.frame(y = rnorm(n), x1 = rnorm(n))
  for (k in 1:nf) dat[[paste0("g", k)]] <- sample(200, n, TRUE)
  form <- as.formula(paste("y ~ x1 +", paste0("f(g", 1:nf, ", model = 'rw1')", collapse = " + ")))
  run(e0, form, dat)
  res0[[as.character(nf)]] <- median(replicate(3, run(e0, form, dat)))
}
f1 <- e1$inla.getOption.default; environment(f1) <- asNamespace("INLA")
assignInNamespace("inla.getOption.default", f1, ns = "INLA")
e2 <- load_repo(files); e2$inla.getOption.default <- f1; environment(e2$inla.getOption.default) <- e2
for (nf in c(2, 20, 60)) {
  dat <- data.frame(y = rnorm(n), x1 = rnorm(n))
  for (k in 1:nf) dat[[paste0("g", k)]] <- sample(200, n, TRUE)
  form <- as.formula(paste("y ~ x1 +", paste0("f(g", 1:nf, ", model = 'rw1')", collapse = " + ")))
  run(e2, form, dat)
  b <- median(replicate(3, run(e2, form, dat)))
  a <- res0[[as.character(nf)]]
  cat(sprintf("nf=%2d rw1 terms: pre current %.3f s, cached %.3f s, x%.2f (saved %.3f s)\n", nf, a, b, a / b, a - b))
}
