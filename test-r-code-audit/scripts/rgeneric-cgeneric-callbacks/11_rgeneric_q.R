################################################################################
#
# inla.rgeneric.q(): the user-facing helper that returns graph/Q of an
# rgeneric model. Profile it and compare against a version that builds the
# symmetric matrix from the upper triangle directly.
#
################################################################################

## ----- Configuration ----------------------------------------------------------
source("helpers.R")
e <- new.env(parent = asNamespace("INLA"))
sys.source(file.path(repo, "rgeneric.R"), envir = e)
sys.source(file.path(repo, "sm.R"), envir = e)
for (f in ls(e)) if (is.function(e[[f]])) environment(e[[f]]) <- e

## ----- Proposed version -------------------------------------------------------------
rgeneric_q_new <- function(rmodel, cmd = c("graph", "Q", "mu", "initial", "log.norm.const", "log.prior", "quit"),
                           theta = NULL) {
  if (missing(cmd)) {
    stop("A value for argument 'cmd' is required.")
  }
  cmd <- match.arg(cmd)
  if (is.character(rmodel)) {
    rmodel <- get(rmodel, envir = parent.frame())
  }
  if (!inherits(rmodel, "inla.rgeneric")) {
    stop("Argument 'rmodel' is not of class 'inla.rgeneric' (usually the output of 'inla.rgeneric.define')")
  }
  func <- rmodel$f$rgeneric$definition
  if (cmd %in% c("Q", "mu", "log.norm.const", "log.prior")) {
    initial <- do.call(what = func, args = list(cmd = "initial", theta = NULL))
    if (length(initial) != length(theta)) {
      stop(paste0(
        "Length of argument theta: ", length(theta),
        ", does not match the length of the initial values in 'rmodel': ", length(initial)
      ))
    }
    if (length(initial) == 0) {
      theta <- NULL
    }
  } else {
    theta <- NULL
  }
  res <- do.call(what = func, args = list(cmd = cmd, theta = theta))
  if (!(cmd %in% c("Q", "graph"))) {
    return(if (cmd %in% "quit") NULL else c(as.numeric(res)))
  }
  if (!(is.matrix(res) || is(res, "Matrix"))) {
    ## optimized output: values in the order of the upper triangle of the graph
    graph <- do.call(what = func, args = list(cmd = "graph"))
    diag(graph) <- 1
    graph <- e$inla.as.sparse(graph)
    idx <- which(graph@i <= graph@j)
    stopifnot(length(idx) == length(res))
    i <- graph@i[idx]
    j <- graph@j[idx]
    x <- as.numeric(res)
  } else {
    if (cmd %in% "Q") {
      Q <- e$inla.as.sparse(res)
    } else {
      diag(res) <- 1
      Q <- e$inla.as.sparse(res, na.rm = TRUE, zeros.rm = TRUE)
      Q@x[] <- 1
    }
    up <- which(Q@i <= Q@j)
    i <- Q@i[up]
    j <- Q@j[up]
    x <- Q@x[up]
  }
  n <- if (exists("Q", inherits = FALSE)) dim(Q)[1] else dim(graph)[1]
  gt <- i < j
  Q <- sparseMatrix(
    i = c(i[!gt], i[gt], j[gt]),
    j = c(j[!gt], j[gt], i[gt]),
    x = c(x[!gt], x[gt], x[gt]),
    index1 = FALSE, dims = c(n, n), repr = "T"
  )
  e$inla.as.sparse(Q)
}

## ----- Checks and timings ---------------------------------------------------------
for (n in c(1e4L, 1e5L)) {
  for (opt in c(FALSE, TRUE)) {
    fun <- if (opt) e$inla.rgeneric.ar1.model.opt else e$inla.rgeneric.ar1.model
    rm <- e$inla.rgeneric.define(fun, n = n, optimize = opt)
    th <- c(0.3, 1.1)
    g0 <- e$inla.rgeneric.q(rm, "graph")
    g1 <- rgeneric_q_new(rm, "graph")
    q0 <- e$inla.rgeneric.q(rm, "Q", theta = th)
    q1 <- rgeneric_q_new(rm, "Q", theta = th)
    cat(sprintf("\nn = %d optimize = %s: graph identical %s, Q identical %s\n", n, opt, identical(g0, g1), identical(q0, q1)))
    tm <- mb(
      graph_current = e$inla.rgeneric.q(rm, "graph"),
      graph_new = rgeneric_q_new(rm, "graph"),
      Q_current = e$inla.rgeneric.q(rm, "Q", theta = th),
      Q_new = rgeneric_q_new(rm, "Q", theta = th),
      times = if (n > 5e4) 5L else 20L
    )
    tm$min <- round(tm$min / 1e3, 2)
    tm$median <- round(tm$median / 1e3, 2)
    names(tm)[2:3] <- c("min_ms", "median_ms")
    print(tm, row.names = FALSE)
  }
}
