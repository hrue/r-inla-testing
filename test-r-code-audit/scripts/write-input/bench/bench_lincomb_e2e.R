## End-to-end: inla() pre phase (inla.call = "") with many lincombs, current vs the
## buffered inla.lincomb.section() from bench_lincomb_section.R.
src_lines <- readLines("/private/tmp/claude-501/s/600391098748/scratchpad/audit/write-input/bench/bench_lincomb_section.R")
cut <- grep("^run_one <- function", src_lines)
eval(parse(text = src_lines[1:(cut - 1)]))      # defines e$inla.lincomb.section.new
e0 <- load_repo(); e1 <- load_repo()
fn <- e$inla.lincomb.section.new; environment(fn) <- e1; e1$inla.lincomb.section <- fn
set.seed(1)
n <- 1e4
dat <- data.frame(y = rnorm(n), x1 = rnorm(n), t = sample(300, n, TRUE), id = sample(1000, n, TRUE))
form <- y ~ x1 + f(id, model = "iid") + f(t, model = "rw2")
norm_ini <- function(wd) { x <- readLines(file.path(wd, "inla.model", "Model.ini")); x <- gsub("file[0-9a-f]+", "F", x); x <- gsub("/m[0-9a-f]+/", "/WD/", x); x[!grepl("^###", x)] }
for (nlc in c(1000, 5000, 20000)) {
  W <- matrix(runif(nlc * 300), nlc, 300); W[W < 0.95] <- 0
  lc <- inla.make.lincombs(t = W, x1 = rep(1, nlc))
  res <- lapply(list(e0, e1), function(env) {
    wd <- fresh_wd()
    t <- system.time(env$inla(form, data = dat, inla.call = "", working.directory = wd, keep = TRUE, lincomb = lc))[["elapsed"]]
    ini <- norm_ini(wd); unlink(wd, recursive = TRUE); list(t = t, ini = ini)
  })
  stopifnot(identical(res[[1]]$ini, res[[2]]$ini))
  cat(sprintf("nlc=%5d: inla() pre phase current %.2f s, buffered lincomb section %.2f s, x%.1f; Model.ini identical\n",
              nlc, res[[1]]$t, res[[2]]$t, res[[1]]$t / res[[2]]$t))
}
