## Verify finding 8: inla.write.hyper cost in context
suppressMessages(library(INLA)); inla.setOption(num.threads = "2:1")
set.seed(1); n <- 1000
d <- data.frame(y = rpois(n, 3), x = rnorm(n), t = 1:n, g = sample(20, n, TRUE), r = sample(50, n, TRUE))
W <- Matrix::bandSparse(50, k = c(-1, 1)); W <- (W + Matrix::t(W)) > 0
fml <- y ~ x + f(t, model = "rw2") + f(g, model = "iid") + f(r, model = "bym2", graph = W)
nh <- 0L; tt <- 0
orig <- INLA:::inla.write.hyper
wrapped <- function(hyper, ...) { nh <<- nh + length(hyper); t0 <- proc.time()[[3]]; on.exit(tt <<- tt + proc.time()[[3]] - t0); orig(hyper, ...) }
environment(wrapped) <- globalenv()
assignInNamespace("inla.write.hyper", wrapped, "INLA")
tot <- system.time(r <- inla(fml, family = "poisson", data = d))[["elapsed"]]
cat(sprintf("hypers written: %d, time in inla.write.hyper %.3f s, total inla() %.3f s\n", nh, tt, tot))
nh <- 0L; tt <- 0
tot <- system.time(r <- inla(y ~ x + f(g, model = "iidkd", order = 3, n = 60), data = data.frame(y = rnorm(60), x = rnorm(60), g = 1:60)))[["elapsed"]]
cat(sprintf("iidkd order 3: hypers written: %d, time in inla.write.hyper %.3f s, total inla() %.3f s\n", nh, tt, tot))
