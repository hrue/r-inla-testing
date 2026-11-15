library(INLA)
n <- 10
A <- matrix(rnorm(n^2) * rbinom(n^2, size = 1, prob = 1/n), n, n)
diag(A) <- rnorm(n)
Q <- inla.as.sparse(A %*% t(A))

m <- 3
B <- matrix(rnorm(n*m), n, m)

X.solve <- inla.qsolve(Q, B, method = "solve")
X.forward <- inla.qsolve(Q, B, method = "forward")
X.backward <- inla.qsolve(Q, B, method = "backward")

print(max(abs(Q %*% X.solve - B)))
