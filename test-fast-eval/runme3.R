n <- 10^6
N <- n
##set.seed(982134)
E <- runif(N) 
S <- runif(N) 
size <- sample(1:10, N, replace = TRUE)
y <- rpois(n, lambda = 1)
d <- runif(N)
d[] <- 1
off <- runif(N)
off.arg <- runif(N)

inla.setOption(num.threads = "1:2")

intercept <- rep(1, n)
r <- inla(y ~ -1 + intercept + offset(off), 
          offset = off.arg, 
          E = E,
          weights = d,
          scale = S, 
          Ntrials  = size, 
          data = list(y = y, E = E, d = d, S = S, 
                      intercept = intercept, size = size, 
                      off = off, off.arg = off.arg),
          control.inla = list(int.strategy = "eb", control.vb = list(enable = FALSE)), 
          family = "nbinomial", 
          control.family = list(variant = 2,
                                hyper = list(size = list(initial = 1, fixed = TRUE))), 
          verbose = FALSE, safe = FALSE, 
          control.expert = list(opt.loglike = FALSE))

rr <- inla(y ~ -1 + intercept + offset(off), 
          offset = off.arg, 
          E = E,
          weights = d,
          scale = S, 
          Ntrials  = size, 
          data = list(y = y, E = E, d = d, S = S, 
                      intercept = intercept, size = size, 
                      off = off, off.arg = off.arg),
          control.inla = list(int.strategy = "eb", control.vb = list(enable = FALSE)), 
          family = "nbinomial", 
          control.family = list(variant = 2,
                                hyper = list(size = list(initial = 1, fixed = TRUE))), 
          verbose = FALSE, safe = FALSE, 
          keep = T, working.directory = ".", 
          control.expert = list(opt.loglike = TRUE))


r$mlik - rr$mlik
r$logfile[grep("Likelihood computations",r$logfile)]
rr$logfile[grep("Likelihood computations",rr$logfile)]
r$cpu.used
rr$cpu.used
