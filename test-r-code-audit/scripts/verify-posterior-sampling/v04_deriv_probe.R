suppressPackageStartupMessages(library(INLA))
print(names(formals(exp)))
fd <- INLA:::inla.deriv.func(exp); print(fd); print(fd(c(0, 1)))
fd2 <- INLA:::inla.deriv.func(plogis); print(fd2)
fd3 <- INLA:::inla.deriv.func(function(x) exp(x) / (1 + exp(x))); print(fd3)
## staleness probe: does Deriv inline a user function from the closure env?
g <- function(x) exp(x)
f <- function(x) 2 * g(x)
d1 <- Deriv::Deriv(f, "x"); print(d1); print(environment(d1))
g <- function(x) x^2
print(d1(1)); print(numDeriv::grad(f, 1))
a <- 3
h <- function(x) a * x^2
dh <- Deriv::Deriv(h, "x"); print(dh)
a <- 5; print(dh(1))
