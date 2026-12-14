## ----- Configuration ----------------------------------------------------------
suppressPackageStartupMessages(library(INLA))
inla.setOption(num.threads = "2:1")
wd <- getwd()
set.seed(1)

## AR1 n = 1e4 with the shipped example model
n <- 10000L
rho <- 0.9
x <- as.numeric(arima.sim(list(ar = rho), n = n) * sqrt(1 - rho^2))
y <- x + rnorm(n, sd = 0.3)
model <- inla.rgeneric.define(inla.rgeneric.ar1.model, n = n)
d_ar1 <- file.path(wd, "m_ar1")
unlink(d_ar1, recursive = TRUE)
t0 <- proc.time()[[3]]
r <- inla(y ~ -1 + f(idx, model = model), data = data.frame(y = y, idx = seq_len(n)),
  keep = TRUE, working.directory = d_ar1,
  control.family = list(hyper = list(prec = list(initial = log(1 / 0.09), fixed = TRUE))))
cat("ar1 fit", proc.time()[[3]] - t0, "s; mlik", r$mlik[1], "\n")
print(r$cpu.used)

## SPDE-like lattice n = 1e4, log.norm.const = numeric(0)
m <- 100L
n <- m * m
dd <- bandSparse(m, k = c(-1, 0, 1), diagonals = list(rep(-1, m - 1), rep(2, m), rep(-1, m - 1)))
I <- Diagonal(m)
G <- as(as(kronecker(I, dd) + kronecker(dd, I), "generalMatrix"), "CsparseMatrix")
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
x <- as.numeric(inla.qsample(1, 2 * (0.3^4 * C + 2 * 0.3^2 * G + GG)))
y <- x + rnorm(n, sd = 0.3)
d_spde <- file.path(wd, "m_spde")
unlink(d_spde, recursive = TRUE)
t0 <- proc.time()[[3]]
r <- inla(y ~ -1 + f(idx, model = model), data = data.frame(y = y, idx = seq_len(n)),
  keep = TRUE, working.directory = d_spde,
  control.family = list(hyper = list(prec = list(initial = log(1 / 0.09), fixed = TRUE))))
cat("spde fit", proc.time()[[3]] - t0, "s; mlik", r$mlik[1], "\n")
print(r$cpu.used)
