inla.setOption(num.threads = "1")

if (FALSE) {
    n <- 10
    Q <- matrix(rnorm(n^2) * rbinom(n^2, size = 1, prob = 1/n), n, n)
    diag(Q) <- 1
    Q <- Q %*% t(Q)
    S <- solve(Q)
    s <- mean(diag(S))
    S <- S / sqrt(s)
    Q <- solve(S)

    inla.setOption(num.threads = "1")
    x <- inla.qsample(10^6, Q = Q)
    INLA:::inla.my.update()
    xx <- inla.qsample(10^6, Q = Q)

    round(dig = 4, cov(t(x)) - cov(t(xx)))
    print(max(abs(cov(t(x)) - cov(t(xx)))))
}


inla.setOption(num.threads = "1")

##Germany <- Germany[1:50, ]
Germany$x <- scale(inla.group(Germany$x))
g = system.file("demodata/germany.graph", package="INLA")

inla.setOption(num.threads = "1")

n <- nrow(Germany)
formula <- Y ~ 0 + f(x, model = "rw2", constr = FALSE, scale.model = FALSE)

r <- inla(formula, family="poisson", data=Germany, E=E,
          control.inla = list(int.strategy = "eb"), 
          control.compute = list(config = TRUE))

xx <- inla.posterior.sample(10000, r, parallel.configs = FALSE)
yy <- inla.posterior.sample.eval(function(...) return (x), xx)
est.ref <- rowMeans(yy)

INLA:::inla.my.update()
xxx <- inla.posterior.sample(10000, r, parallel.configs = FALSE)
yyy <- inla.posterior.sample.eval(function(...) return (x), xxx)
est <- rowMeans(yyy)

plot((est.ref), (r$summary.random$x$mean))
abline(a = 0, b = 1)
lines((est.ref), (est))

