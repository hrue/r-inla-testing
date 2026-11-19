n <- 10
M <- matrix(1, n, n)
g <- inla.read.graph(M)
if (TRUE) {
    ##INLA:::inla.my.update()
    library(Matrix)
    library(sTiles)
    inla.setOption(smtp = "stiles")
}

y <- 1:n
formula <- y ~ f(idx, model = "bym2", graph = g, constr = TRUE)
r <- inla(formula,
          data = data.frame(y, idx = 1:n), 
          family = "poisson", 
          safe = F, verbose = !T, debug = !TRUE)


