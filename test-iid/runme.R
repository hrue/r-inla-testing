N <- 5
R <- 10
x <- 1:N
s <- 0.0001
y <- 1:(N*R)

## these two should be the same

r <- inla(y ~ -1 + f(xx, model = "iid", values = 1:N, 
                     hyper = list(prec = list(initial = 0,
                                              fixed = TRUE)),
                     replicate = rr), 
          data = list(N = N,
                      R = R, 
                      y = y,
                      xx = rep(x, each = R),
                      rr = rep(1:R, N)),
          verbose = !TRUE, safe = FALSE, 
          family = "gaussian",
          control.family = list(hyper = list(prec = list(initial = log(1/s^2),
                                                         fixed = TRUE))))

rr <- inla(y ~ -1 + f(xx, model = "iid", values = levels(xx), 
                      hyper = list(prec = list(initial = 0,
                                               fixed = TRUE)),
                      replicate = rr), 
           data = list(N = N,
                       R = R, 
                       y = y,
                       xx = rep(as.factor(x), each = R),
                       rr = rep(1:R, N)),
           verbose = !TRUE, safe = FALSE, 
           family = "gaussian",
           control.family = list(hyper = list(prec = list(initial = log(1/s^2),
                                                          fixed = TRUE))))

r$summary.random$xx$mean - rr$summary.random$xx$mean


