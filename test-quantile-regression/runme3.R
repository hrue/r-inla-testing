n <- 300
size <- sample(1:10, n, replace = TRUE)
x <- rnorm(n)
eta <- 1 + 0.3 * x
prob <-  1/(1 + exp(-eta))
y <- rbinom(n, size = size, prob = prob)

q = 0.9

r = inla(y ~ 1 + x,
    data = data.frame(y, x, size),
    family = "binomial",
    Ntrials = size, 
    control.family = list(control.link = list(model = "quantile",
                                              quantile = q)),
    keep = TRUE,
    working.directory = ".", 
    verbose=!TRUE)
