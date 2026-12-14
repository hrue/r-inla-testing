source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/write-input/common.R")
e <- load_repo(c("utils.R", "fmesher-io.R", "create.data.file.R"))
n <- 1e6; set.seed(1); y <- rnorm(n); y[sample(n, n / 10)] <- NA
dd <- tempfile(tmpdir = wd_root); dir.create(dd)
e$inla.create.data.file(y.orig = y, family = "gaussian", data.dir = dd, file = file.path(dd, "x"))
prof_summary(function() for (i in 1:5) e$inla.create.data.file(y.orig = y, family = "gaussian", data.dir = dd, file = file.path(dd, "x")), interval = 0.002, top = 15)
unlink(dd, recursive = TRUE)
