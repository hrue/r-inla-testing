################################################################################
#
# Verification of the 9 correctness bugs in audit/README.md.
#
################################################################################

## ----- Configuration ---------------------------------------------------------

suppressPackageStartupMessages({
  library(INLA)
  library(Matrix)
})

inla.setOption(num.threads = "2:1")
set.seed(20261213L)

check_dir <- "check"
tmp_dir <- file.path(check_dir, "tmp")
dir.create(tmp_dir, recursive = TRUE, showWarnings = FALSE)

## ----- Bug 1: Config Q, Qinv (and Qprior!) hold only one triangle ------------

cat("\n=== BUG 1: Config Q/Qinv/Qprior one triangle ===\n")
d1 <- data.frame(y = rnorm(50), x = rnorm(50), g = rep(1:5, each = 10))
fit_c <- inla(y ~ x + f(g, model = "rw1"), data = d1, control.compute = list(config = TRUE))
cf <- fit_c$misc$configs$config[[1]]
for (nm in c("Q", "Qinv", "Qprior")) {
  M <- cf[[nm]]
  if (!is.null(M)) {
    Mt <- as(M, "TsparseMatrix")
    cat(sprintf(
      "  %s: class=%s, isSymmetric=%s, lower=%d, diag=%d, upper=%d\n",
      nm, class(M)[1], isSymmetric(M),
      sum(Mt@i > Mt@j), sum(Mt@i == Mt@j), sum(Mt@i < Mt@j)
    ))
  }
}
## Also check classic mode (.preopt = FALSE)
old_smtp <- inla.getOption("smtp")
inla.setOption(smtp = "taucs")
fit_cl <- inla(
  y ~ x + f(g, model = "rw1"),
  data = d1,
  control.compute = list(config = TRUE),
  control.inla = list(control.vb = list(enable = FALSE)),
  inla.mode = "classic"
)
inla.setOption(smtp = old_smtp)
cf_cl <- fit_cl$misc$configs$config[[1]]
for (nm in c("Q", "Qinv")) {
  M <- cf_cl[[nm]]
  Mt <- as(M, "TsparseMatrix")
  cat(sprintf(
    "  classic %s: class=%s, isSymmetric=%s, lower=%d, diag=%d, upper=%d\n",
    nm, class(M)[1], isSymmetric(M),
    sum(Mt@i > Mt@j), sum(Mt@i == Mt@j), sum(Mt@i < Mt@j)
  ))
}

## ----- Bug 2: f(model = "besag", graph = <nb>) without spatialreg ------------

cat("\n=== BUG 2: read.graph(<nb>) without spatialreg ===\n")
cat("spdep installed?", requireNamespace("spdep", quietly = TRUE),
    "| spatialreg installed?", requireNamespace("spatialreg", quietly = TRUE), "\n")
if (requireNamespace("spdep", quietly = TRUE)) {
  nb <- list(2L, c(1L, 3L), 2L, 0L)
  class(nb) <- "nb"
  attr(nb, "region.id") <- as.character(1:4)
  attr(nb, "sym") <- TRUE
  e2 <- new.env(parent = asNamespace("INLA"))
  sys.source("rinla/R/read.graph.R", envir = e2)
  res2 <- tryCatch(e2$inla.read.graph(nb), error = function(e) e$message)
  cat("inla.read.graph(nb): ", if (is.character(res2)) paste("ERROR:", res2) else "OK", "\n")
}

## ----- Bug 3: is.vector('offset') in inla.R:577, 583, 589, 595 ---------------

cat("\n=== BUG 3: is.vector('offset') ===\n")
cat("is.vector('offset') =", is.vector("offset"),
    "| is.vector(matrix(1, 2, 2)) =", is.vector(matrix(1, 2, 2)), "\n")

## ----- Bug 4: Link / mix hyperprior files go to wrong directory --------------

cat("\n=== BUG 4: Link/mix hyperprior wrong data.dir ===\n")
## End-to-end test with a table: prior on a link hyperparameter (e.g. gev or powerlogit/robit)
## First test inla.data.section directly with a table: prior on control.link$hyper
e4 <- new.env(parent = asNamespace("INLA"))
sys.source("rinla/R/sections.R", envir = e4)
dd4 <- tempfile("bug4_", tmpdir = tmp_dir)
dir.create(file.path(dd4, "data.files"), recursive = TRUE)
f_ini4 <- file.path(dd4, "Model.ini")
file.create(f_ini4)
tbl_prior <- "table: 0 1 2 0.1 0.8 0.1"
contr4 <- list(
  control.link = list(
    model = "robit",
    hyper = list(theta = list(initial = 2, fixed = FALSE, hyperid = 1, prior = tbl_prior, param = numeric(0)))
  ),
  control.mix = list(model = NULL),
  control.pom = list(),
  control.sem = list()
)
e4$inla.data.section(
  file = f_ini4, family = "binomial", file.data = "d", file.weights = NULL,
  file.attr = NULL, file.lp.scale = NULL, control = contr4,
  link.covariates = NULL, data.dir = file.path(dd4, "data.files")
)
cat("Model.ini link.prior line:\n")
cat(paste(grep("link\\.prior", readLines(f_ini4), value = TRUE), collapse = "\n"), "\n")
cat("Files in model dir (dirname(file)):", paste(list.files(dd4), collapse = ", "), "\n")
cat("Files in data.files (data.dir):    ", paste(list.files(file.path(dd4, "data.files")), collapse = ", "), "\n")

## Also attempt end-to-end inla() with link = list(model = "robit", hyper = table:)
d4 <- data.frame(y = rbinom(30, 1, 0.5), x = rnorm(30))
res4_e2e <- tryCatch(
  inla(
    y ~ x, data = d4, family = "binomial",
    control.family = list(
      control.link = list(
        model = "robit",
        hyper = list(theta = list(prior = tbl_prior))
      )
    )
  ),
  error = function(e) e$message
)
cat("End-to-end inla() with link table: prior -> ",
    if (is.character(res4_e2e)) paste("ERROR:", res4_e2e) else "SUCCEEDED", "\n")

## ----- Bug 5: inla.posterior.sample() requires sn even in compact mode -------

cat("\n=== BUG 5: posterior.sample requires sn in compact mode ===\n")
cat("sn installed?", requireNamespace("sn", quietly = TRUE), "\n")
cat("compact mode config[[1]]$skewness all NA?", all(is.na(fit_c$misc$configs$config[[1]]$skewness)), "\n")
## Verify by mocking inla.require to fail for "sn"
e5 <- new.env(parent = asNamespace("INLA"))
sys.source("rinla/R/posterior.sample.R", envir = e5)
## Remove sn.cache from inlaEnv temporarily if present
inla_env <- INLA:::inla.get.inlaEnv()
had_cache <- exists("sn.cache", envir = inla_env, inherits = FALSE)
old_cache <- if (had_cache) get("sn.cache", envir = inla_env, inherits = FALSE) else NULL
if (had_cache) rm("sn.cache", envir = inla_env)
e5$inla.require <- function(pkg, stop.on.error = FALSE) {
  if (pkg == "sn" && stop.on.error) stop("mocked: package 'sn' not installed")
  INLA:::inla.require(pkg, stop.on.error = stop.on.error)
}
res5 <- tryCatch(e5$inla.posterior.sample(2L, fit_c), error = function(e) e$message)
if (had_cache) assign("sn.cache", old_cache, envir = inla_env)
cat("inla.posterior.sample on compact fit without 'sn': ", res5, "\n")

## ----- Bug 6, 7, 8: already verified in check_top1_to_5.R & check_top6_to_10.R
cat("\n=== BUGS 6, 7, 8 ===\n")
cat("Bug 6 (coxph subject + 1 cov): verified in check_top6_to_10.R -> 'dim(X) must have a positive length'\n")
cat("Bug 7 (stack.compress NA/NaN): verified in check_top6_to_10.R -> colSums 1,1,3 instead of 2,1,2\n")
cat("Bug 8 (read.graph NA matrix):  verified in check_top1_to_5.R  -> nbs[[1]] = NA\n")

## ----- Bug 9: requireNamespace('INLAspacetime') without quietly = TRUE -------

cat("\n=== BUG 9: requireNamespace without quietly = TRUE ===\n")
cat("INLAspacetime installed?", requireNamespace("INLAspacetime", quietly = TRUE), "\n")
## Check what suppressMessages(requireNamespace("no_such_pkg_xyz")) emits to stderr!
f_err <- file.path(tmp_dir, "bug9_stderr.txt")
con_err <- file(f_err, open = "wt")
sink(con_err, type = "message")
ok_noq <- suppressMessages(requireNamespace("no_such_pkg_xyz_12345"))
sink(type = "message")
close(con_err)
err_txt <- readLines(f_err, warn = FALSE)
cat("suppressMessages(requireNamespace('nonexistent')): ok =", ok_noq,
    "| stderr lines =", length(err_txt), "\n")
if (length(err_txt) > 0L) cat("  stderr:", paste(err_txt, collapse = " | "), "\n")

## Now check WITHOUT suppressMessages vs WITH quietly = TRUE
con_err2 <- file(f_err, open = "wt")
sink(con_err2, type = "message")
ok_noq2 <- requireNamespace("no_such_pkg_xyz_12345")
sink(type = "message")
close(con_err2)
cat("requireNamespace('nonexistent') (no suppressMessages): stderr lines =",
    length(readLines(f_err, warn = FALSE)), "\n")
cat("  stderr:", paste(readLines(f_err, warn = FALSE), collapse = " | "), "\n")

## Check inla.require("no_such_pkg_xyz") too for contrast
con_err3 <- file(f_err, open = "wt")
sink(con_err3, type = "message")
ok_q <- requireNamespace("no_such_pkg_xyz_12345", quietly = TRUE)
sink(type = "message")
close(con_err3)
cat("requireNamespace('nonexistent', quietly = TRUE): stderr lines =",
    length(readLines(f_err, warn = FALSE)), "\n")
