## Shared setup: load INLA, source repository versions of the stack-spde files
suppressPackageStartupMessages({
  library(INLA)
  library(Matrix)
  library(fmesher)
})
repo <- "/Users/haziqj/GitHub/r-inla/.claude/worktrees/r-inla-speed-audit-42a1c5/rinla/R"
e <- new.env(parent = asNamespace("INLA"))
for (f in c("stack.R", "spde.common.R", "spde2.R", "group.R", "barrier.R", "sm.R")) {
  sys.source(file.path(repo, f), envir = e)
}

make_mesh <- function(target = 5000, seed = 1) {
  set.seed(seed)
  bnd <- matrix(c(0, 0, 1, 0, 1, 1, 0, 1), 4, 2, byrow = TRUE)
  ## max.edge tuned to give about `target` nodes
  me <- 0.0239 * sqrt(5000 / target)
  fm_mesh_2d(loc.domain = bnd, max.edge = c(me, 4 * me), offset = c(0.02, 0.1))
}

make_stacks <- function(mesh, n, n_pred = 1e4, seed = 2, compress = TRUE, fun = e$inla.stack) {
  set.seed(seed)
  loc <- matrix(runif(2 * n), n, 2)
  A_obs <- e$inla.spde.make.A(mesh, loc = loc)
  covar <- data.frame(x1 = rnorm(n), x2 = rnorm(n), fac = sample(letters[1:10], n, TRUE))
  y <- rnorm(n)
  spde_idx <- e$inla.spde.make.index("spatial", mesh$n)
  st_obs <- fun(
    data = list(y = y),
    A = list(A_obs, 1),
    effects = list(c(list(Intercept = 1), spde_idx), covar),
    tag = "obs", compress = compress
  )
  loc_p <- matrix(runif(2 * n_pred), n_pred, 2)
  A_pred <- e$inla.spde.make.A(mesh, loc = loc_p)
  st_pred <- fun(
    data = list(y = NA),
    A = list(A_pred, 1),
    effects = list(c(list(Intercept = 1), spde_idx),
                   data.frame(x1 = rnorm(n_pred), x2 = rnorm(n_pred),
                              fac = sample(letters[1:10], n_pred, TRUE))),
    tag = "pred", compress = compress
  )
  st_field <- fun(
    data = list(y = NA),
    A = list(1),
    effects = list(c(list(Intercept = 1), spde_idx)),
    tag = "field", compress = compress
  )
  list(obs = st_obs, pred = st_pred, field = st_field)
}

## Median elapsed time (seconds) over `reps` runs
tm <- function(expr, reps = 3) {
  f <- eval(call("function", NULL, substitute(expr)), parent.frame())
  median(vapply(seq_len(reps), function(i) system.time(f(), gcFirst = FALSE)[[3]], 0))
}
cmp <- function(label, old, new, ok, reps = 3) {
  t_old <- tm(old(), reps); t_new <- tm(new(), reps)
  cat(sprintf("%-45s old %9.2f ms  new %8.2f ms  ratio %6.1fx  identical=%s\n",
              label, 1000 * t_old, 1000 * t_new, t_old / max(t_new, 1e-6), ok))
  invisible(c(t_old, t_new))
}
