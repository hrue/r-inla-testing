data(Germany)
g = system.file("demodata/germany.graph", package="INLA")
source(system.file("demodata/Bym-map.R", package="INLA"))
graph = inla.read.graph(g)
n <- graph$n
G <- inla.graph2matrix(graph)
GG <- bdiag(G, G, G, G, G)
A <- matrix(1, 1, n)
constr <- list(A = as.matrix(bdiag(A, A, A, A, A)), e = rep(0, 5))

GG[GG != 0] <- -1
diag(GG) <- 0
diag(GG) <- -rowSums(GG)
GG <- inla.as.sparse(GG)
system.time( {a <- INLA:::inla.scale.model(GG, constr) })


