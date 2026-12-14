suppressPackageStartupMessages({library(INLA); library(fmesher)})
inla.setOption(num.threads = "2:1")
set.seed(1)
bnd <- matrix(c(0, 0, 1, 0, 1, 1, 0, 1), 4, 2, byrow = TRUE)
mesh <- fm_mesh_2d(loc.domain = bnd, max.edge = c(0.035, 0.14), offset = c(0.02, 0.1))
nt <- nrow(mesh$graph$tv)
cx <- rowMeans(matrix(mesh$loc[mesh$graph$tv, 1], nt, 3)); cy <- rowMeans(matrix(mesh$loc[mesh$graph$tv, 2], nt, 3))
barrier <- which(cx > 0.6 & cy < 0.5)
t_model <- system.time(bm <- suppressWarnings(suppressMessages(inla.barrier.pcmatern(mesh, barrier.triangles = barrier, prior.range = c(0.3, 0.5), prior.sigma = c(1, 0.5)))))[[3]]
n <- 300; loc <- matrix(runif(2 * n), n, 2)
A <- inla.spde.make.A(mesh, loc)
y <- rnorm(n)
stk <- inla.stack(data = list(y = y), A = list(A, 1), effects = list(s = 1:mesh$n, b0 = rep(1, n)))
t_fit <- system.time(r <- inla(y ~ 0 + b0 + f(s, model = bm), data = inla.stack.data(stk),
  control.predictor = list(A = inla.stack.A(stk))))[[3]]
cat(sprintf("mesh nodes %d: barrier model setup (incl fem) %.2f s, inla() fit %.2f s\n", mesh$n, t_model, t_fit))
