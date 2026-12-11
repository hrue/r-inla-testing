n <- 10^2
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
y[sample(1:n, floor(n/4), replace = TRUE)] <- NA
d <- runif(N)

Y <- matrix(NA, N, m)
off <- runif(N)
off.arg <- runif(N)

size[1:(2*n)] <- pmax(y[1:(2*n)], size[1:(2*n)])

k <- 0
j <- sample(1:2, n, replace = TRUE)
idx <- which(j == 1)
## E[idx] <- 0 ## to check that E=0 is working
Y[(1:n)[idx] + k, 1] <- y[(1:n)[idx] + k]
idx <- which(j == 2)
Y[(1:n)[idx] + k, 2] <- y[(1:n)[idx] + k]


k <- n
j <- sample(1:2, n, replace = TRUE)
idx <- which(j == 1)
Y[(1:n)[idx] + k, 1] <- y[(1:n)[idx] + k]
idx <- which(j == 2)
Y[(1:n)[idx] + k, 2] <- y[(1:n)[idx] + k]

k <- 2*n
j <- sample(3:4, n, replace = TRUE)
idx <- which(j == 3)
Y[(1:n)[idx] + k, 3] <- y[(1:n)[idx] + k]
idx <- which(j == 4)
Y[(1:n)[idx] + k, 4] <- y[(1:n)[idx] + k]

k <- 3*n
j <- sample(3:4, n, replace = TRUE)
idx <- which(j == 3)
Y[(1:n)[idx] + k, 3] <- y[(1:n)[idx] + k]
idx <- which(j == 4)
Y[(1:n)[idx] + k, 4] <- y[(1:n)[idx] + k]

k <- 4*n
j <- 5
Y[1:n + k, j] <- y[1:n + k] 
Y[sample(1:n + k, 100, replace = TRUE), j] <- NA

inla.setOption(num.threads = "1:2")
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
          control.predictor = list(link = 1), 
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
           ##keep = TRUE, working.directory = ".", 
           control.predictor = list(link = 1), 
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
          control.predictor = list(link = 1), 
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
           ##keep = T, working.directory = ".", 
           verbose = FALSE, safe = FALSE, 
           control.predictor = list(link = 1), 
           control.expert = list(opt.loglike = TRUE))

r$mlik - rr$mlik
r$logfile[grep("Likelihood computations",r$logfile)]
rr$logfile[grep("Likelihood computations",rr$logfile)]
r$cpu.used
rr$cpu.used
