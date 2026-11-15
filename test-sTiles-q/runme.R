library(INLA)
library(sTiles)

n = 10
## A = matrix(runif(n^2), n, n)
## Q = A %*% t(A)

rho = 0.9
Q = toeplitz(c(1+rho^2, -rho,  rep(0, n-3), -rho)) / (1-rho^2)


A <- rbind(rep(1/n, n), (1:n)-n/2.0)
e <- rnorm(2)
nc <- 5
A <- matrix(rnorm(n*nc), nc, n)
e <- rnorm(nc)
constr <- list(A = A, e = e)

Q = inla.as.sparse(Q)
Q.inv = inla.qinv(Q, constr = constr)

Q.graph <- Q
Q.graph[Q.graph != 0.0] <- 1
Qi <- solve(Q)
if (!is.null(constr)) {
    Q.inv.dense <- Qi - Qi %*% t(A) %*% solve( A %*% Qi %*% t(A)) %*% A %*% Qi
} else {
    Q.inv.dense <- Qi
}
Q.inv.dense <- Q.inv.dense * Q.graph
Q.inv.dense <- inla.as.sparse(Q.inv.dense)

round(dig=4,Q.inv)
round(dig=4,Q.inv.dense)
round(dig=4,abs(Q.inv - Q.inv.dense))
