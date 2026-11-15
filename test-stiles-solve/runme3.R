library(mvtnorm)
INLA:::inla.my.update()
inla.parse.num.threads <- function(...) INLA:::inla.parse.num.threads(...)

eval.cnormal <- function(X, Q, mu = rep(0, nrow(Q)), constr = NULL)
{
    if (is.null(constr)) {
        return(dmvnorm(t(X),
                       mean = mu, 
                       sigma = solve(as.matrix(Q)),
                       log = TRUE))
    } else {
        A <- constr$A
        e <- constr$e
        nc <- length(e)
        n <- nrow(Q)
        
        S <- solve(Q)
        mu.c <- mu - S %*% t(A) %*% solve(A %*% S %*% t(A)) %*% (A %*% mu - e)
        cov.c <- S - S %*% t(A) %*% solve(A %*% S %*% t(A)) %*% A %*% S
        cov.c.inv <- INLA:::inla.ginv(cov.c, rankdef = nc)
        ev <- eigen(cov.c, symmetric = TRUE)$values

        r <- numeric(ncol(X))
        for(i in seq_len(ncol(X))) {
            r[i] <- -(n-nc)/2.0 * log(2*pi) - 0.5 * sum(log(ev[1:(n-nc)])) -
                0.5 * t(X[, i] - mu.c) %*% cov.c.inv %*% (X[, i] - mu.c)
        }
        return (r)
    }
}

eval.cnormal2 <- function(X, Q, mu = rep(0, nrow(Q)), constr = NULL)
{
    if (is.null(constr)) {
        return(dmvnorm(t(X),
                       mean = mu, 
                       sigma = solve(as.matrix(Q)),
                       log = TRUE))
    } else {
        A <- constr$A
        S <- solve(as.matrix(Q))
        a <- dmvnorm(t(X), mean = mu, sigma = S, log = TRUE)
        b <- dmvnorm(t(A %*% X), sigma = A %*% S %*% t(A), mean = A %*% mu, log = TRUE)
        return (a - b - 0.5 * determinant(A %*% t(A))$modulus)
    }
}

sample.cnormal <- function(ns = 1, Q, mu = rep(0, nrow(Q)), constr = NULL)
{
    X <- t(rmvnorm(ns, mean = mu, sigma = solve(Q)))
    if (!is.null(constr)) {
        S <- solve(Q)
        A <- constr$A
        e <- constr$e
        n <- nrow(Q)
        M <- S %*% t(A) %*% solve(A %*% S %*% t(A))
        for(i in seq_len(ns)) {
            X[, i] <- X[, i] - M %*% (A %*% X[, i] - e)
        }
    }
    return (X)
}

n <- 10
m <- 3
Q <- matrix(rnorm(n^2), n, n)
Q <- Q %*% t(Q)
Z <- matrix(rnorm(m*n), n, m)

nc <- 2
constr <- list(A = matrix(rnorm(nc * n), nc, n), e = rnorm(nc))

ns <- 3
X <- sample.cnormal(ns, Q = Q, constr = constr)

for(i in seq_len(ns)) {
    print(constr$A %*% X[, i]- constr$e)
}
print(eval.cnormal(X, Q, constr = constr))
print(eval.cnormal2(X, Q, constr = constr))
print(inla.qsample(m, Q = Q, b = NULL, mu = NULL, sample = X, constr = constr)$logdens)

b <- rnorm(n)

XX <- inla.qsample(m, Q = Q, b = b, mu = NULL, constr = constr, logdens = TRUE)
print(XX$logdens)
YY <- inla.qsample(sample = XX$sample, Q = Q, b = b, mu = NULL, constr = constr,
                   logdens = TRUE)
print(YY$logdens)

XX <- inla.qsample(m, Q = Q, b = b, mu = NULL, constr = NULL, logdens = TRUE)
print(XX$logdens)
print(eval.cnormal(XX$sample, Q = Q, mu = solve(Q, b)))
YY <- inla.qsample(sample = XX$sample, Q = Q, b = b, mu = NULL, constr = NULL,
                   logdens = TRUE)
print(YY$logdens) 
