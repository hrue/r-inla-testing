n <- 10^4
x1 <- rnorm(n)
mu1<- runif(1)
x2 <- rnorm(n)
mu2 <- runif(1)
E <- runif(n)

eta1 <- mu1 + 0.3 * x1
eta2 <- mu2 + 0.4 * x2

sim <- function(eta1, eta2, E) {
    n <- length(eta1)
    y <- numeric(n)
    ys <- 0:100
    prob <- exp(eta1) / (1 +exp(eta1))
    for(i in 1:n) {
        lambda <- E[i] * exp(eta2[i])
        p <- (1-prob[i]) * dpois(ys, lambda)
        p[1] <- prob[i]  + p[1]
        y[i] <- sample(ys, 1, prob = p)
    }
    return (y)
}

y <- sim(eta1, eta2, E)

r <- inla(
    inla.mdata(y, E), cbind(1, x)
