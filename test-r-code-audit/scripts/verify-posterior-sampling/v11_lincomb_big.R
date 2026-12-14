suppressPackageStartupMessages({library(INLA); library(Matrix)})
aud <- "/private/tmp/claude-501/s/600391098748/scratchpad/audit/posterior-sampling"
en <- new.env(parent = asNamespace("INLA")); sys.source(file.path(aud, "lincomb_new.R"), envir = en)
set.seed(1); nr <- 20000L
A <- sparseMatrix(i = rep(1:nr, each = 3), j = sample(5000, 3 * nr, TRUE), x = runif(3 * nr), dims = c(nr, 5000))
to <- system.time(a <- inla.make.lincombs("(Intercept)" = rep(1, nr), s = A))[["elapsed"]]
tn <- system.time(b <- en$inla.make.lincombs("(Intercept)" = rep(1, nr), s = A))[["elapsed"]]
cat(sprintf("make.lincombs 20000 rows x 3 nnz: installed %.2f s, new %.3f s, identical %s\n", to, tn, identical(a, b)))
