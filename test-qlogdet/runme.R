n <- 3000

Q <- matrix(rnorm(n^2) * rbinom(n^2, prob = 1/n, size = 1), n, n)
diag(Q) <- diag(Q)+n
Q <- inla.as.sparse(Q %*% t(Q))

##inla.qsample(1, Q = Q)
d = 0:3
nd <- length(d)
tref <- Sys.time()
r <- inla.qlogdet(Q = Q, d = d)
print(Sys.time() - tref)
r

if (FALSE) {
    tref <- Sys.time()
    for(i in seq_along(d)) {
        rr <- inla.qlogdet(Q = Q + d[i] * Diagonal(n), d = d)
    }
    print(Sys.time() - tref)
}

ld <- numeric(nd)
for(i in seq_along(d)) {
    ld[i] <- as.numeric(determinant(as.matrix(Q + d[i] * Diagonal(n)))$modulus)
}
print(cbind(r, ld, r-ld))


