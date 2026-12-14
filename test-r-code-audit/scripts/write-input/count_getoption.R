source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/write-input/common.R")
cat("detectCores(all.tests=TRUE, logical=FALSE) time per call:\n")
print(system.time(for (i in 1:20) parallel::detectCores(all.tests = TRUE, logical = FALSE))[["elapsed"]] / 20)
cat("inla.getOption('smtp') per call:\n")
print(system.time(for (i in 1:20) inla.getOption("smtp"))[["elapsed"]] / 20)
cnt <- 0L
trace(parallel::detectCores, tracer = quote(cnt <<- cnt + 1L), print = FALSE, where = asNamespace("parallel"))
e <- load_repo()
for (nf in c(2, 60)) {
  n <- 1e4
  set.seed(1)
  dat <- data.frame(y = rnorm(n), x1 = rnorm(n))
  for (k in 1:nf) dat[[paste0("g", k)]] <- sample(200, n, TRUE)
  form <- as.formula(paste("y ~ x1 +", paste0("f(g", 1:nf, ", model = 'rw1')", collapse = " + ")))
  wd <- fresh_wd()
  cnt <- 0L
  t <- system.time(e$inla(form, data = dat, inla.call = "", working.directory = wd, keep = TRUE))
  cat(sprintf("nf = %d: detectCores() called %d times during inla() pre phase; pre elapsed %.3f s\n", nf, cnt, t[3]))
  unlink(wd, recursive = TRUE)
}
