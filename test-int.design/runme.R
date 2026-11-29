n = 300
idx <- c(1:(n/2), rep(NA, n/2))
iidx <- c(rep(NA, n/2), 1:(n/2))

y <- rnorm(n) + 1/(1:n)
int.design <- cbind(rnorm(n), rnorm(n), rnorm(n), 1)
int.design.user <- cbind(0.1 * rnorm(n), (8) + rnorm(n), (8) + rnorm(n), 1)

r = inla(y ~ -1 + f(idx) + f(iidx),
         data = data.frame(y, iidx, idx), 
         control.inla = list(
             int.strategy = "eb"), 
         safe = FALSE, 
         verbose=!T)
r = inla(y ~ -1 + f(idx) + f(iidx),
         data = data.frame(y, iidx, idx), 
         control.inla = list(
             int.strategy = "user.std",
             int.design = int.design), 
         safe = FALSE, 
         verbose=!T)
r = inla(y ~ -1 + f(idx) + f(iidx),
         data = data.frame(y, iidx, idx), 
         control.inla = list(
             int.strategy = "user",
             int.design = int.design.user), 
         safe = FALSE, 
         verbose=!T)
r = inla(y ~ -1 + f(idx) + f(iidx), 
         data = data.frame(y, iidx, idx), 
         control.inla = list(
             int.strategy = "ccd"), 
         safe = FALSE, 
         verbose=!T)
r = inla(y ~ -1 + f(idx) + f(iidx),
         data = data.frame(y, iidx, idx), 
         control.inla = list(
             int.strategy = "grid"
             ), 
         safe = FALSE, 
         verbose=!T)

r = inla(y ~ 1,
         data = data.frame(y, iidx, idx), 
         control.inla = list(
             int.strategy = "grid"), 
         family = "stdnormal", 
         safe = FALSE, 
         verbose=!T)
