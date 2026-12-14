source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/graph-q-utils/common.R")
A <- grid_adj(5, 5, drop = 0.5)
Q <- Diagonal(25, rowSums(A)) - A
Q <- INLA::inla.as.sparse(Q)
print(class(Q))
i <- 1:3
QQ <- Q[i, i, drop = FALSE]; print(class(QQ))
Q2 <- Q; Q2[i, i] <- 2 * QQ; print(class(Q2))
r <- INLA::inla.scale.model(Q, constr = list(A = matrix(1, 1, 25), e = 0)); print(class(r)); print(length(r@x)); print(length(Q@x))
