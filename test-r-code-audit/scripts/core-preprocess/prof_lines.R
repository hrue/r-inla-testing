source("load_repo.R")
e <- load_repo()
## re-source inla.R with srcrefs for line profiling (not compiled)
sys.source(file.path(repo_r, "inla.R"), envir = e, keep.source = TRUE)
args <- commandArgs(TRUE)
scen <- if (length(args)) args[1] else "A"
set.seed(1)
if (scen == "A") {
  n <- 1e6
  d <- data.frame(y = rnorm(n), x1 = rnorm(n), x2 = rnorm(n), x3 = rnorm(n), x4 = rnorm(n), x5 = rnorm(n))
  fml <- y ~ x1 + x2 + x3 + x4 + x5
} else if (scen == "B") {
  n <- 1e4; nf <- 30
  d <- data.frame(y = rnorm(n), x = rnorm(n))
  for (j in 1:nf) d[[paste0("i", j)]] <- sample(1:100, n, TRUE)
  fml <- as.formula(paste("y ~ x +", paste0("f(i", 1:nf, ", model = 'iid')", collapse = " + ")))
} else if (scen == "C") {
  n <- 2e4
  d <- data.frame(y = rnorm(n), x = rnorm(n), g = factor(sample(sprintf("L%04d", 1:2000), n, TRUE)))
  fml <- y ~ x + g
} else if (scen == "D") {
  ## big n with f() terms: n = 1e6, 3 covariates, 3 f() terms (iid, rw2 on grouped covariate, ar1)
  n <- 1e6
  d <- data.frame(y = rnorm(n), x1 = rnorm(n), x2 = rnorm(n), x3 = rnorm(n),
                  id = sample(1:5000, n, TRUE), t = sample(1:300, n, TRUE), s = sample(1:1000, n, TRUE))
  fml <- y ~ x1 + x2 + x3 + f(id, model = "iid") + f(t, model = "rw2") + f(s, model = "ar1")
}
invisible(e$inla(y ~ 1, data = d[1:100, , drop = FALSE], inla.call = ""))
t0 <- proc.time(); invisible(e$inla(fml, data = d, inla.call = "")); print(proc.time() - t0)
Rprof(paste0("lines_", scen, ".out"), interval = 0.002, event = "elapsed", line.profiling = TRUE)
invisible(e$inla(fml, data = d, inla.call = ""))
Rprof(NULL)
s <- summaryRprof(paste0("lines_", scen, ".out"), lines = "show")
bl <- s$by.line
bl <- bl[grepl("inla.R", rownames(bl)), ]
print(head(bl[order(-bl$total.time), ], 30))
