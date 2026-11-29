G = function(Alpha, Beta) {
    return (pgamma(Beta, shape = Alpha, rate = 1.0))
}

n = 3000
x = rnorm(n)
eta = 1 + 0.3 * x
alpha = 0.5
T = 10
m = 150
y = numeric(n)
prob = numeric(m+1)

for(i in 1:n) {
    ## compute the discrete probability distribution
    beta = alpha * exp(eta[i])
    G_prev <- G(0*alpha, beta*T)
    for(j in 1:m) {
        yy = j-1
        G_new <- G((yy + 1) * alpha,  beta * T)
        prob[j] = G_prev - G_new
        G_prev <- G_new
    }
    y[i] = sample(0:m, size=1, prob = prob)
}

r = inla(y ~ 1 + x, 
         data = data.frame(y, x), 
         family = "gammacount",
         control.fixed = list(prec.intercept = 1, prec = 1), 
         control.compute = list(cpo = TRUE))
r = inla.rerun(r)

summary(r)

