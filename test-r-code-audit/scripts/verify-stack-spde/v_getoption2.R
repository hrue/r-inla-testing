source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/verify-stack-spde/common.R")
src <- readLines(file.path(repo, "options.R"))
i <- grep("nt = max(1, min(16, parallel::detectCores", src, fixed = TRUE)
stopifnot(length(i) == 1)
src[i] <- "    nt <- inla.default.num.threads()"
src <- c(src, "inla.default.num.threads <- function() {
    envir <- inla.get.inlaEnv()
    nt <- get0('default.num.threads', envir = envir, inherits = FALSE)
    if (is.null(nt)) {
        nt <- max(1, min(16, parallel::detectCores(all.tests = TRUE, logical = FALSE)))
        assign('default.num.threads', nt, envir = envir)
    }
    nt
}")
tf <- tempfile(fileext = ".R"); writeLines(src, tf)
eo <- src_env("options.R")
en <- new.env(parent = asNamespace("INLA")); sys.source(tf, envir = en)
cat("identical getOption():", identical(eo$inla.getOption(), en$inla.getOption()), "\n")
cat("identical num.threads default:", identical(eo$inla.getOption.default(), en$inla.getOption.default()), "\n")
library(microbenchmark)
print(microbenchmark(old_get = eo$inla.getOption("keep"), new_get = en$inla.getOption("keep"),
  old_set = eo$inla.setOption("keep", FALSE), new_set = en$inla.setOption("keep", FALSE), times = 50), signif = 3)
## fmesher_deprecate cost via a deprecated wrapper with installed INLA
inla.setOption(fmesher.evolution.warn = FALSE)
set.seed(1); loc <- matrix(runif(20), 10, 2)
print(microbenchmark(wrapper = suppressWarnings(INLA::inla.mesh.segment(loc[1:4, ])),
  direct = fmesher::fm_segm(loc[1:4, ]), times = 30), signif = 3)
