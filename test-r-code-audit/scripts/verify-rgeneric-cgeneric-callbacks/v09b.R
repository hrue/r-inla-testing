suppressPackageStartupMessages({ library(INLA); library(Matrix) })
m <- inla.rgeneric.define(inla.rgeneric.ar1.model, n = 46341L)
r <- try(inla.rgeneric.q(m, "graph"))
print(class(r))
