n <- 10^6
N <- n
##set.seed(982134)
E <- runif(N)
y <- rpois(n, lambda = 1)
d <- runif(N)
d[] <- 1
off <- runif(N)
off.arg <- runif(N)

inla.setOption(num.threads = "1:1")

intercept <- rep(1, n)
r <- inla(y ~ -1 + intercept + offset(off), 
          offset = off.arg, 
          E = E,
          weights = d,
          data = list(y = y, E = E, d = d, 
                      intercept = intercept, 
                      off = off, off.arg = off.arg),
          control.inla = list(int.strategy = "eb", control.vb = list(enable = FALSE)), 
          family = "nbinomial", 
          control.family = list(hyper = list(size = list(initial = 0, fixed = TRUE))), 
          verbose = FALSE, safe = FALSE, 
          control.expert = list(opt.loglike = FALSE))

rr <- inla(y ~ -1 + intercept + offset(off), 
          offset = off.arg, 
          E = E,
          weights = d,
          data = list(y = y, E = E, d = d, 
                      intercept = intercept, 
                      off = off, off.arg = off.arg),
          control.inla = list(int.strategy = "eb", control.vb = list(enable = FALSE)), 
          family = "nbinomial", 
          control.family = list(hyper = list(size = list(initial = 0, fixed = TRUE))), 
          verbose = FALSE, safe = FALSE, 
          control.expert = list(opt.loglike = TRUE))


r$mlik - rr$mlik
r$logfile[grep("Likelihood computations",r$logfile)]
rr$logfile[grep("Likelihood computations",rr$logfile)]
r$cpu.used
rr$cpu.used
