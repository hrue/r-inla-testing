data(Germany)
Germany$x <- scale(Germany$x)
g = system.file("demodata/germany.graph", package="INLA")
source(system.file("demodata/Bym-map.R", package="INLA"))

##inla.setOption(num.threads = "1")

n <- nrow(Germany)
formula <- Y ~ f(region, model="besag", graph=g) + x
formula <- Y ~ 0 + f(x, model = "rw2",  scale.model = !TRUE)

r <- inla(formula, family="poisson", data=Germany, E=E,
          control.predictor=list(link=1),
          control.inla = list(int.strategy = "eb"), 
          control.compute = list(config = TRUE),
          verbose = T)

inla.setOption(num.threads = "1")
xx <- inla.posterior.sample(1000, r)
yy <- inla.posterior.sample.eval(
    function(...) return (x), 
    xx, return.matrix = TRUE)
est.ref <- rowMeans(yy)

INLA:::inla.my.update()

xxx <- inla.posterior.sample(1000, r)
yyy <- inla.posterior.sample.eval(
    function(...) return (x), 
    xxx, return.matrix = TRUE)
est <- rowMeans(yyy)

plot(sort(est.ref), sort(r$summary.random$x$mean))
abline(a = 0, b = 1)
lines(sort(est.ref), sort(est))

