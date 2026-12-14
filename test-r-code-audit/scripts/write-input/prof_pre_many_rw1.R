source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/write-input/common.R")
e <- load_repo()
args <- commandArgs(TRUE)
nf <- if (length(args) > 0) as.numeric(args[1]) else 60
n <- if (length(args) > 1) as.numeric(args[2]) else 1e5
set.seed(1)
dat <- data.frame(y = rnorm(n), x1 = rnorm(n))
for (k in 1:nf) dat[[paste0("g", k)]] <- sample(200, n, TRUE)
form <- as.formula(paste("y ~ x1 +", paste0("f(g", 1:nf, ", model = 'rw1')", collapse = " + ")))
wd <- fresh_wd()
prof_summary(function() e$inla(form, data = dat, inla.call = "", working.directory = wd, keep = TRUE,
                               control.predictor = list(compute = TRUE)), top = 40)
ini <- readLines(list.files(wd, "Model.ini", recursive = TRUE, full.names = TRUE))
cat("Model.ini lines:", length(ini), "\n")
cat("data dir size:", system(paste("du -sh", wd), intern = TRUE), "\n")
unlink(wd, recursive = TRUE)
