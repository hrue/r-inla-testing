n <- 10^6
m <- 5
N <- m*n
N2 <- n * 2

E <- runif(N) 
S <- runif(N) 
size <- sample(1:10, N, replace = TRUE)
y <- c(rpois(n, lambda = 1),
       rpois(n, lambda = 1),
       rnorm(n),
       rnorm(n),
       rbinom(n, size = size[1:n + 4 * n], prob = 0.5))
d <- runif(N)
Y <- matrix(NA, N, m)
off <- runif(N)
off.arg <- runif(N)

k <- 0
for(j in 1:m) {
    Y[1:n + k, j] <- y[1:n + k]
    k <- k + n
}

inla.setOption(num.threads = "1:1")
intercept <- as.factor(rep(1:m, each = n))

r <- inla(Y ~ -1 + intercept + offset(off), 
          offset = off.arg, 
          E = E,
          weights = d,
          scale = S, 
          Ntrials  = size, 
          data = list(Y = Y, E = E, d = d, S = S, 
                      intercept = intercept, size = size, 
                      off = off, off.arg = off.arg),
          control.inla = list(int.strategy = "eb",
                              control.vb = list(enable = FALSE),
                              compute.initial.values = FALSE), 
          family = c("poisson", "nbinomial", "normal", "stdnormal", "binomial"), 
          control.family = list(list(), 
                                list(variant = 2,
                                     hyper = list(size = list(initial = 5, fixed = TRUE))), 
                                list(hyper = list(prec = list(initial = 0, fixed = TRUE))),
                                list(),
                                list()), 
          verbose = FALSE, safe = FALSE, 
          control.expert = list(opt.loglike = FALSE))

rr <- inla(Y ~ -1 + intercept + offset(off), 
           offset = off.arg, 
           E = E,
           weights = d, 
           scale = S, 
           Ntrials = size, 
           data = list(Y = Y, E = E, d = d, S = S, 
                       intercept = intercept, size = size, 
                       off = off, off.arg = off.arg),
           control.inla = list(int.strategy = "eb",
                               control.vb = list(enable = FALSE),
                               compute.initial.values = FALSE), 
           family = c("poisson", "nbinomial", "normal", "stdnormal", "binomial"), 
           control.family = list(list(), 
                                 list(variant = 2,
                                      hyper = list(size = list(initial = 5, fixed = TRUE))), 
                                 list(hyper = list(prec = list(initial = 0, fixed = TRUE))),
                                 list(),
                                 list()), 
           ##           keep = T, working.directory = ".", 
           verbose = FALSE, safe = FALSE, 
           control.expert = list(opt.loglike = TRUE))

r$mlik - rr$mlik
r$logfile[grep("Likelihood computations",r$logfile)]
rr$logfile[grep("Likelihood computations",rr$logfile)]
r$cpu.used
rr$cpu.used

cat("\n\nset d[]=1\n\n")
d[] <-  1
r <- inla(Y ~ -1 + intercept + offset(off), 
          offset = off.arg, 
          E = E,
          weights = d,
          scale = S, 
          Ntrials  = size, 
          data = list(Y = Y, E = E, d = d, S = S, 
                      intercept = intercept, size = size, 
                      off = off, off.arg = off.arg),
          control.inla = list(int.strategy = "eb",
                              control.vb = list(enable = FALSE),
                              compute.initial.values = FALSE), 
          family = c("poisson", "nbinomial", "normal", "stdnormal", "binomial"), 
          control.family = list(list(), 
                                list(variant = 2,
                                     hyper = list(size = list(initial = 5, fixed = TRUE))), 
                                list(hyper = list(prec = list(initial = 0, fixed = TRUE))),
                                list(),
                                list()), 
          verbose = FALSE, safe = FALSE, 
          control.expert = list(opt.loglike = FALSE))

rr <- inla(Y ~ -1 + intercept + offset(off), 
           offset = off.arg, 
           E = E,
           weights = d, 
           scale = S, 
           Ntrials = size, 
           data = list(Y = Y, E = E, d = d, S = S, 
                       intercept = intercept, size = size, 
                       off = off, off.arg = off.arg),
           control.inla = list(int.strategy = "eb",
                               control.vb = list(enable = FALSE),
                               compute.initial.values = FALSE), 
           family = c("poisson", "nbinomial", "normal", "stdnormal", "binomial"), 
           control.family = list(list(), 
                                 list(variant = 2,
                                      hyper = list(size = list(initial = 5, fixed = TRUE))), 
                                 list(hyper = list(prec = list(initial = 0, fixed = TRUE))),
                                 list(),
                                 list()), 
           ##           keep = T, working.directory = ".", 
           verbose = FALSE, safe = FALSE, 
           control.expert = list(opt.loglike = TRUE))

r$mlik - rr$mlik
r$logfile[grep("Likelihood computations",r$logfile)]
rr$logfile[grep("Likelihood computations",rr$logfile)]
r$cpu.used
rr$cpu.used
