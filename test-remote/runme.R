library(INLA)
INLA:::inla.my.update()
inla.setOption(inla.call = "remote")
r <- inla(y ~ 1, data = data.frame(y = 0),
          control.compute = list(smtp = "taucs"),
          verbose = TRUE)
summary(r)
