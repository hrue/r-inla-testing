## ----- Configuration ----------------------------------------------------------
suppressPackageStartupMessages({
  library(INLA)
  library(Matrix)
})
## Cached-template variant of the shipped AR1 example (my own implementation)
ar1_cached <- function(cmd = c("graph", "Q", "mu", "initial", "log.norm.const", "log.prior", "quit"),
                       theta = NULL) {
  envir <- parent.env(environment())
  interpret.theta <- function() list(prec = exp(theta[1L]), rho = 2 * exp(theta[2L]) / (1 + exp(theta[2L])) - 1.0)
  template <- function() {
    if (is.null(envir$Q.template)) {
      i <- c(1L, n, 2L:(n - 1L), 1L:(n - 1L))
      j <- c(1L, n, 2L:(n - 1L), 2L:n)
      assign("Q.template", Matrix::sparseMatrix(i = i, j = j, x = rep(1, length(i)), repr = "T"), envir = envir)
    }
    envir$Q.template
  }
  graph <- function() template()
  Q <- function() {
    param <- interpret.theta()
    Q <- template()
    Q@x <- param$prec / (1 - param$rho^2) * c(1L, 1L, rep(1 + param$rho^2, n - 2L), rep(-param$rho, n - 1L))
    Q
  }
  mu <- function() numeric(0)
  log.norm.const <- function() numeric(0)
  log.prior <- function() 0
  initial <- function() c(1, 1)
  quit <- function() invisible()
  if (is.null(theta)) theta <- initial()
  do.call(match.arg(cmd), args = list())
}
for (n in c(1000L, 10000L, 100000L)) {
  m0 <- inla.rgeneric.define(inla.rgeneric.ar1.model, n = n)
  m1 <- inla.rgeneric.define(ar1_cached, n = n)
  f0 <- m0$f$rgeneric$definition; f1 <- m1$f$rgeneric$definition
  th <- c(0.3, 1.2)
  a <- f0("Q", th); b <- f1("Q", th)
  w0 <- function() INLA::inla.rgeneric.wrapper("Q", m0$f$rgeneric, th)
  w1 <- function() INLA::inla.rgeneric.wrapper("Q", m1$f$rgeneric, th)
  tm <- summary(microbenchmark::microbenchmark(model_old = f0("Q", th), model_new = f1("Q", th),
    rt_old = w0(), rt_new = w1(), times = 50), unit = "us")
  cat(sprintf("n=%6d identical Q %s, graph %s, wrapper %s | model Q %6.0f -> %6.0f us (%.1fx) | round trip %6.0f -> %6.0f us (%.1fx)\n",
    n, identical(a, b), identical(f0("graph"), f1("graph")), identical(w0(), w1()),
    tm$median[1], tm$median[2], tm$median[1] / tm$median[2], tm$median[3], tm$median[4], tm$median[3] / tm$median[4]))
}
