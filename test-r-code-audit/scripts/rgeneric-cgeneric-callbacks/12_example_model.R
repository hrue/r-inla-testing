################################################################################
#
# Per-call cost of the shipped example rgeneric model (inla.rgeneric.ar1.model)
# against the same model with the sparsity template cached in the model
# environment (the pattern the rgeneric vignette already recommends for other
# quantities), with the repository wrapper and with proposal B.
#
################################################################################

## ----- Configuration ----------------------------------------------------------
source("helpers.R")
e <- new.env(parent = asNamespace("INLA"))
sys.source(file.path(repo, "rgeneric.R"), envir = e)
sys.source(file.path(repo, "sm.R"), envir = e)
p <- new.env(parent = asNamespace("INLA"))
sys.source("proposed_wrapper.R", envir = p)

## Example model with the Q template cached in 'envir'; graph() and Q() reuse it
ar1_cached <- function(cmd = c("graph", "Q", "mu", "initial", "log.norm.const", "log.prior", "quit"),
                       theta = NULL) {
  envir <- parent.env(environment())
  interpret.theta <- function() {
    list(prec = exp(theta[1L]), rho = 2 * exp(theta[2L]) / (1 + exp(theta[2L])) - 1.0)
  }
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
    Q@x <- param$prec / (1 - param$rho^2) *
      c(1L, 1L, rep(1 + param$rho^2, n - 2L), rep(-param$rho, n - 1L))
    Q
  }
  mu <- function() numeric(0)
  log.norm.const <- function() {
    param <- interpret.theta()
    prec.innovation <- param$prec / (1.0 - param$rho^2)
    n * (-0.5 * log(2 * pi) + 0.5 * log(prec.innovation)) + 0.5 * log(1.0 - param$rho^2)
  }
  log.prior <- function() {
    param <- interpret.theta()
    dgamma(param$prec, shape = 1, rate = 1, log = TRUE) + theta[1L] + dnorm(theta[2L], mean = 0, sd = 1, log = TRUE)
  }
  initial <- function() rep(1, 2)
  quit <- function() invisible()
  if (!length(theta)) theta <- initial()
  do.call(match.arg(cmd), args = list())
}

## The repository wrapper (post-model part), as in 05_wrapper_Q_bench.R
cur_Q <- function(res) {
  Q <- e$inla.as.sparse(res)
  idx <- which(Q@i <= Q@j)
  as.numeric(c(dim(Q)[1L], length(Q@i[idx]), Q@i[idx], Q@j[idx], Q@x[idx]))
}

th <- c(0.3, 1.2)
for (n in c(1e3L, 1e4L, 1e5L)) {
  m0 <- e$inla.rgeneric.define(e$inla.rgeneric.ar1.model, n = n)$f$rgeneric$definition
  m1 <- e$inla.rgeneric.define(ar1_cached, n = n)$f$rgeneric$definition
  stopifnot(identical(m0("Q", th), m1("Q", th)), identical(m0("graph", NULL)@i, m1("graph", NULL)@i))
  key0 <- paste0("m0_", n)
  key1 <- paste0("m1_", n)
  invisible(p$rgeneric.graph.B(m0("graph", NULL), key0))
  invisible(p$rgeneric.graph.B(m1("graph", NULL), key1))
  stopifnot(identical(cur_Q(m0("Q", th)), cur_Q(m1("Q", th))))
  tm <- mb(
    model_Q_example = m0("Q", th),
    model_Q_cached_template = m1("Q", th),
    roundtrip_example_cur_wrapper = cur_Q(m0("Q", th)),
    roundtrip_example_B_wrapper = p$rgeneric.Q.B(m0("Q", th), key0),
    roundtrip_cached_B_wrapper = p$rgeneric.Q.B(m1("Q", th), key1),
    lnc_call = m0("log.norm.const", th),
    dot_packages = .packages(),
    times = if (n > 5e4) 40L else 200L
  )
  tm$ratio <- round(tm$median[3] / tm$median, 2)
  cat(sprintf("\n--- n = %d (ratio = round trip with example + current wrapper / row) ---\n", n))
  print(tm, row.names = FALSE)
}
