##INLA:::inla.my.update(b = T)

n <- 2000
loc <- seq(0, n-1, length.out=n)
h.size <- diff(range(loc)) / (n-1)
x <- loc / n
r <- inla(y ~ -1 + f(loc, model = "prw2", values = loc,
                     hyper = list(prec = list(initial = 0, fixed = TRUE), 
                                  range = list(param = c(70, 0.5, h.size, 0),
                                               initial = log(400),
                                               fixed = TRUE))), 
          family = "stdnormal",
          data = data.frame(y = NA , loc),
          control.compute = list(config = TRUE))

Q <- r$misc$configs$config[[1]]$Qprior
Q <- (Q + t(Q))
diag(Q) <- diag(Q) / 2
S <- solve(Q)
plot(S[1, ])
rho <- S[1, 2]

cfun <- function(x, b) (1 + b * x ) * exp(-b * x)

x <- 0:1000
plot(x, S[1000, 1000:2000], type = "l", lwd = 15, col = "black")
lines(x, cfun(x, 0.0086), lwd = 3, col = "yellow")
