n <- 30
x <- rnorm(n, sd = .5)
intercept <- runif(1)
beta.x <- runif(1, 0.5, 1.5)
eta <- intercept + beta.x * x

inla.setOption(num.threads = "1:1")

xi <- -0.3
p.intercept <- inla.link.invcgevit(intercept, tail = xi)
prob <- inla.link.invcgevit(eta, tail = xi)
size <- 2
y <- rbinom(n, size = size, prob = prob)

rprior.func = function(lprec) {
    return (dgamma(exp(lprec), a, b, log = TRUE) + lprec)
}
rprior <- inla.rprior.define(rprior.func, a = 100, b = 100)


prior.expression = "expression:
a = 100;
b = 100;
precision = exp(lprec);
logdens = log(b^a) - lgamma(a)
+ (a-1)*lprec - b*precision;
ljacobian = lprec;
return(logdens + ljacobian);"

prior.func = function(lprec) {
    a = 100; b = 100;
    return (dgamma(exp(lprec), a, b, log = TRUE) + lprec)
}
lprec = seq(-10, 10, len=1000)
prior.table = paste(c("table:", cbind(lprec, prior.func(lprec))),
                    sep = "", collapse = " ")

r <- inla(y ~ 1 + x,
          data = data.frame(y, x), 
          family = "binomial",
          Ntrials = size,
          control.inla = list(cmin = 0, int.strategy = "eb"), 
          control.fixed = list(remove.names = "(Intercept)"),
          control.family = list(
              control.link =
                  list(model = "cgevit",
                       hyper = list(tail = list(prior = "pcegptail",
                                                param = c(7.7, -0.5555, 0.5555)),
                                    p0 = list(initial = 0, prior = prior.table)))), 
          verbose = !TRUE,
          working.directory = ".", keep = TRUE)

rr <- inla(y ~ 1 + x,
          data = data.frame(y, x), 
          family = "binomial",
          Ntrials = size,
          control.inla = list(cmin = 0, int.strategy = "eb"), 
          control.fixed = list(remove.names = "(Intercept)"),
          control.family = list(
              control.link =
                  list(model = "cgevit",
                       hyper = list(tail = list(prior = "pcegptail",
                                                param = c(7.7, -0.5555, 0.5555)),
                                    p0 = list(initial = 0, prior = rprior)))), 
          verbose = !TRUE,
          working.directory = ".", keep = TRUE)

rrr <- inla(y ~ 1 + x,
          data = data.frame(y, x), 
          family = "binomial",
          Ntrials = size,
          control.inla = list(cmin = 0, int.strategy = "eb"), 
          control.fixed = list(remove.names = "(Intercept)"),
          control.family = list(
              control.link =
                  list(model = "cgevit",
                       hyper = list(tail = list(prior = "pcegptail",
                                                param = c(7.7, -0.5555, 0.5555)),
                                    p0 = list(initial = 0, prior = prior.expression)))), 
          verbose = !TRUE,
          working.directory = ".", keep = TRUE)

r$mlik
rr$mlik
rrr$mlik


