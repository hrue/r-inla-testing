################################################################################
#
# End-to-end check of proposal B inside the real inla binary. The binary
# sources a one-line proxy inla.rgeneric.wrapper() into the embedded R and
# then load()s the rgeneric RData file into the same global environment, so
# an object called inla.rgeneric.wrapper saved in that file replaces the
# proxy. Run the same model directory with the original and the patched
# file and compare outputs and rgeneric time.
#
################################################################################

## ----- Configuration ----------------------------------------------------------
source("helpers.R")
inla.setOption(num.threads = "1:1")
source("wrapper_B_full.R")
args <- commandArgs(trailingOnly = TRUE)
case <- if (length(args)) args[1] else "ar1"
bin <- inla.binary.path()
Sys.setenv(R_HOME = R.home())

## ----- Model -----------------------------------------------------------------------
set.seed(1)
if (case == "ar1") {
  n <- 10000L
  rho <- 0.9
  x <- as.numeric(arima.sim(list(ar = rho), n = n) * sqrt(1 - rho^2))
  y <- x + rnorm(n, sd = 0.3)
  model <- inla.rgeneric.define(inla.rgeneric.ar1.model, n = n)
} else {
  m <- as.integer(if (length(args) > 1) args[2] else 100L)
  n <- m * m
  d <- bandSparse(m, k = c(-1, 0, 1), diagonals = list(rep(-1, m - 1), rep(2, m), rep(-1, m - 1)))
  I <- Diagonal(m)
  G <- as(as(kronecker(I, d) + kronecker(d, I), "generalMatrix"), "CsparseMatrix")
  GG <- as(as(G %*% G, "generalMatrix"), "CsparseMatrix")
  C <- Diagonal(n)
  spde_model <- function(cmd = c("graph", "Q", "mu", "initial", "log.norm.const", "log.prior", "quit"),
                         theta = NULL) {
    interpret.theta <- function() list(tau = exp(theta[1L]), kappa = exp(theta[2L]))
    graph <- function() (GG != 0) + (G != 0) + C
    Q <- function() {
      p <- interpret.theta()
      p$tau * (p$kappa^4 * C + 2 * p$kappa^2 * G + GG)
    }
    mu <- function() numeric(0)
    log.norm.const <- function() numeric(0)
    log.prior <- function() dnorm(theta[1L], 0, 1, log = TRUE) + dnorm(theta[2L], log(0.3), 1, log = TRUE)
    initial <- function() c(0, log(0.3))
    quit <- function() invisible()
    if (!length(theta)) theta <- initial()
    do.call(match.arg(cmd), args = list())
  }
  model <- inla.rgeneric.define(spde_model, n = n, C = C, G = G, GG = GG)
  Qtrue <- environment(model$f$rgeneric$definition)$GG
  x <- as.numeric(inla.qsample(1, 2 * (0.3^4 * C + 2 * 0.3^2 * G + GG)))
  y <- x + rnorm(n, sd = 0.3)
}

wd0 <- file.path(getwd(), paste0("e2e_", case, "_orig"))
unlink(wd0, recursive = TRUE)
r <- inla(y ~ -1 + f(idx, model = model), data = data.frame(y = y, idx = seq_len(n)),
  keep = TRUE, working.directory = wd0, control.family = list(hyper = list(prec = list(initial = log(1 / 0.09), fixed = TRUE))))
cat(sprintf("R-side fit: mlik = %.6f\n", r$mlik[1]))

## ----- Patch a copy of the model directory --------------------------------------
wd1 <- file.path(getwd(), paste0("e2e_", case, "_B"))
unlink(wd1, recursive = TRUE)
dir.create(wd1)
file.copy(file.path(wd0, "."), wd1, recursive = TRUE)
ini <- readLines(file.path(wd1, "inla.model", "Model.ini"))
ini <- gsub(wd0, wd1, ini, fixed = TRUE)
writeLines(ini, file.path(wd1, "inla.model", "Model.ini"))
rfile <- sub("^.*rgeneric.file *= *\\$inladatadir/", "", grep("rgeneric.file", ini, value = TRUE))
rfile <- trimws(rfile)
rpath <- file.path(wd1, "inla.model", "data.files", rfile)
tmp <- new.env()
load(rpath, envir = tmp)
nm <- ls(tmp, all.names = TRUE)
inla.rgeneric.wrapper <- inla.rgeneric.wrapper.B
assign(nm, get(nm, tmp))
save(list = c(nm, "inla.rgeneric.wrapper"), file = rpath, compress = TRUE)

## ----- Run the binary on both directories ----------------------------------------
run <- function(wd, tag) {
  mdir <- file.path(wd, "inla.model")
  unlink(Sys.glob(file.path(mdir, "results.files*")), recursive = TRUE)
  out <- system2(bin, c("-v", "-t1:1", "Model.ini"), stdout = TRUE, stderr = TRUE,
    env = character(0))
  out
}
owd <- getwd()
res <- list()
for (tag in c("orig", "B")) {
  wd <- if (tag == "orig") wd0 else wd1
  setwd(file.path(wd, "inla.model"))
  unlink(Sys.glob("results.files-000000000[1-9]"), recursive = TRUE)
  t0 <- proc.time()[[3]]
  out <- system2(bin, c("-v", "-t1:1", "Model.ini"), stdout = TRUE, stderr = TRUE)
  el <- proc.time()[[3]] - t0
  setwd(owd)
  res[[tag]] <- out
  cat(sprintf("\n[%s] wall %.2f s\n", tag, el))
  cat(grep("rgeneric-time|fn-calls=|Marginal likelihood|Total  ", out, value = TRUE), sep = "\n")
}
## Compare all numerical result files byte by byte
f0 <- list.files(file.path(wd0, "inla.model"), pattern = "", recursive = TRUE, full.names = FALSE)
f0 <- grep("^results.files.*-0000000001/", f0, value = TRUE)
same <- vapply(f0, function(f) {
  a <- file.path(wd0, "inla.model", f)
  b <- file.path(wd1, "inla.model", f)
  file.exists(b) && identical(readBin(a, "raw", file.size(a)), readBin(b, "raw", file.size(b)))
}, logical(1))
cat(sprintf("\nresult files compared: %d, byte-identical: %d\n", length(same), sum(same)))
if (any(!same)) print(head(names(same)[!same], 20))
