n <- 10^6
E <- runif(n)
y <- sample(0:100, n, replace = TRUE)

r <- inla(y ~ 1,
          data = data.frame(y, E),
          E = E,
          family = "poisson",
          verbose = TRUE,
          keep = TRUE,
          inla.call = "", 
          working.directory = ".",
          control.expert = list(opt.loglike = TRUE))


