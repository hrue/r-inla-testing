ex <- parse("/private/tmp/claude-501/s/600391098748/scratchpad/audit/verify-stack-spde/v_compress.R")
stop_at <- which(vapply(ex, function(z) any(grepl("environment(e2", deparse(z), fixed = TRUE)), NA))
for (i in 1:stop_at) eval(ex[[i]])
inla.setOption(num.threads = "2:1")
set.seed(1)
bnd <- matrix(c(0, 0, 1, 0, 1, 1, 0, 1), 4, 2, byrow = TRUE)
mesh <- fm_mesh_2d(loc.domain = bnd, max.edge = c(0.035, 0.14), offset = c(0.02, 0.1))
n <- 2e4; np <- 5e3
loc <- matrix(runif(2 * n), n, 2); lp <- matrix(runif(2 * np), np, 2)
spde <- inla.spde2.pcmatern(mesh, prior.range = c(0.3, 0.5), prior.sigma = c(1, 0.5))
idx <- inla.spde.make.index("s", mesh$n)
x1 <- rnorm(n); y <- 1 + x1 + rnorm(n); x1p <- rnorm(np)
build <- function(comp_fun) {
  so <- e$inla.stack(data = list(y = y), A = list(inla.spde.make.A(mesh, loc), 1),
    effects = list(c(list(b0 = 1), idx), list(x1 = x1)), tag = "obs", compress = FALSE, remove.unused = FALSE)
  sp <- e$inla.stack(data = list(y = NA), A = list(inla.spde.make.A(mesh, lp), 1),
    effects = list(c(list(b0 = 1), idx), list(x1 = x1p)), tag = "pred", compress = FALSE, remove.unused = FALSE)
  so <- comp_fun(so); sp <- comp_fun(sp)
  comp_fun(e$inla.stack(so, sp, compress = FALSE, remove.unused = FALSE))
}
t_old <- system.time(st_old <- build(e$inla.stack.compress))[[3]]
t_new <- system.time(st_new <- build(e2$inla.stack.compress))[[3]]
cat(sprintf("mesh %d, n %g + %g pred: stack build old %.2f s new %.2f s identical=%s\n", mesh$n, n, np, t_old, t_new, identical(st_old, st_new)))
t_old2 <- system.time(st_old <- build(e$inla.stack.compress))[[3]]; t_new2 <- system.time(st_new <- build(e2$inla.stack.compress))[[3]]; cat(sprintf("repeat: old %.2f new %.2f\n", t_old2, t_new2))
t_fit <- system.time(r <- inla(y ~ 0 + b0 + x1 + f(s, model = spde), data = inla.stack.data(st_old, spde = spde),
  control.predictor = list(A = inla.stack.A(st_old), compute = TRUE)))[[3]]
cat(sprintf("inla() fit wall %.2f s; cpu.used: %s\n", t_fit, paste(names(r$cpu.used), round(r$cpu.used, 2), collapse = " ")))
