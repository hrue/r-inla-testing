## End-to-end Pre-phase benchmark: current repo code (e0) versus all proposed
## core-preprocess patches (e1 = P1-P4 helper caches + inla_patched.R P5-P8).
## Uses inla.call = "" so only the R preprocessing (incl. file writing) runs.
## Correctness: data.files written by both are compared as multisets of MD5s.
source("load_repo.R")
source("patches.R")
e0 <- load_repo()
e1 <- apply_patches(load_repo())
sys.source("inla_patched.R", envir = e1, keep.source = FALSE)
for (nm in c("inla", "inla.core", "inla.core.safe")) assign(nm, compiler::cmpfun(get(nm, envir = e1)), envir = e1)
## Make inla.interpret.formula() call each environment's own f() (the package
## calls INLA::f, which here would be the installed, unpatched namespace copy).
route_f <- function(env, fname) {
  fn <- get("inla.interpret.formula", envir = env)
  txt <- gsub("INLA::f(", paste0(fname, "("), deparse(body(fn)), fixed = TRUE)
  body(fn) <- parse(text = paste(txt, collapse = "\n"))[[1]]
  assign("inla.interpret.formula", compiler::cmpfun(fn), envir = env)
  assign(fname, get("f", envir = env), envir = globalenv())
}
route_f(e0, "e0_f"); route_f(e1, "e1_f")

scen <- function(name) {
  set.seed(1)
  if (name == "tiny") {
    n <- 1000; d <- data.frame(y = rnorm(n), x = rnorm(n), i = sample(1:50, n, TRUE))
    list(f = y ~ x + f(i, model = "iid"), d = d, reps = 10)
  } else if (name == "B_30f") {
    n <- 1e4; d <- data.frame(y = rnorm(n), x = rnorm(n))
    for (j in 1:30) d[[paste0("i", j)]] <- sample(1:100, n, TRUE)
    list(f = as.formula(paste("y ~ x +", paste0("f(i", 1:30, ", model = 'iid')", collapse = " + "))), d = d, reps = 3)
  } else if (name == "C_fac2000") {
    n <- 2e4; d <- data.frame(y = rnorm(n), x = rnorm(n), g = factor(sample(sprintf("L%04d", 1:2000), n, TRUE)))
    list(f = y ~ x + g, d = d, reps = 2)
  } else if (name == "A_1e6_p5") {
    n <- 1e6; d <- data.frame(y = rnorm(n), x1 = rnorm(n), x2 = rnorm(n), x3 = rnorm(n), x4 = rnorm(n), x5 = rnorm(n))
    list(f = y ~ x1 + x2 + x3 + x4 + x5, d = d, reps = 3)
  } else if (name == "D_1e6_3f") {
    n <- 1e6
    d <- data.frame(y = rnorm(n), x1 = rnorm(n), x2 = rnorm(n), x3 = rnorm(n),
                    id = sample(1:5000, n, TRUE), t = sample(1:300, n, TRUE), s = sample(1:1000, n, TRUE))
    list(f = y ~ x1 + x2 + x3 + f(id, model = "iid") + f(t, model = "rw2") + f(s, model = "ar1"), d = d, reps = 3)
  }
}

files_md5 <- function(env, s) {
  wd <- tempfile("wd"); dir.create(wd)
  invisible(env$inla(s$f, data = s$d, inla.call = "", working.directory = wd, keep = TRUE))
  ff <- list.files(file.path(wd, "inla.model", "data.files"), full.names = TRUE)
  m <- sort(unname(tools::md5sum(ff)))
  unlink(wd, recursive = TRUE)
  m
}

args <- commandArgs(TRUE)
for (name in args) {
  s <- scen(name)
  invisible(e0$inla(y ~ 1, data = s$d[1:100, , drop = FALSE], inla.call = ""))
  invisible(e1$inla(y ~ 1, data = s$d[1:100, , drop = FALSE], inla.call = ""))
  m0 <- files_md5(e0, s); m1 <- files_md5(e1, s)
  ## e0 writes one orphan duplicate covariate file per f() term (P6)
  same <- identical(unique(m0), unique(m1)) && all(m1 %in% m0)
  t0 <- t1 <- numeric(s$reps)
  for (k in seq_len(s$reps)) {
    gc(); t0[k] <- system.time(e0$inla(s$f, data = s$d, inla.call = ""))[["elapsed"]]
    gc(); t1[k] <- system.time(e1$inla(s$f, data = s$d, inla.call = ""))[["elapsed"]]
  }
  cat(sprintf("%-10s files: cur=%d new=%d same-content=%s | Pre median cur=%.3fs new=%.3fs speedup=%.2fx\n",
              name, length(m0), length(m1), same, median(t0), median(t1), median(t0) / median(t1)))
}
