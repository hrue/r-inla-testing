## Step (b) only: keep one qinv per component, replace the sparse sub-assignment
inla.scale.model.internal <- function(Q, constr = NULL, eps = sqrt(.Machine$double.eps)) {
  N <- nrow(Q)
  marg.var <- rep(0, N)
  Q <- inla.as.sparse(Q)
  g <- inla.read.graph(Q)
  fac.node <- rep(1, N)
  single <- logical(N)
  for (k in seq_len(g$cc$n)) {
    i <- g$cc$nodes[[k]]
    n <- length(i)
    if (n == 1) {
      single[i] <- TRUE
      marg.var[i] <- 1
    } else {
      QQ <- Q[i, i, drop = FALSE]
      cconstr <- constr
      if (!is.null(constr)) {
        cconstr$A <- constr$A[, i, drop = FALSE]
        eeps <- eps
        idx.zero <- which(rowSums(abs(cconstr$A)) == 0)
        if (length(idx.zero) > 0) {
          cconstr$A <- cconstr$A[-idx.zero, , drop = FALSE]
          cconstr$e <- cconstr$e[-idx.zero]
        }
      } else {
        eeps <- 0
      }
      res <- inla.qinv(QQ + Diagonal(n) * max(diag(QQ)) * eeps, constr = cconstr)
      fac <- exp(mean(log(diag(res))))
      fac.node[i] <- fac
      marg.var[i] <- diag(res) / fac
    }
  }
  Q@x <- Q@x * fac.node[Q@i + 1L]
  if (any(single)) {
    on.diag <- (Q@i == Q@j) & single[Q@i + 1L]
    Q@x[on.diag] <- 1
    miss <- setdiff(which(single), Q@i[on.diag] + 1L)
    if (length(miss)) {
      Q@i <- c(Q@i, as.integer(miss - 1L))
      Q@j <- c(Q@j, as.integer(miss - 1L))
      Q@x <- c(Q@x, rep(1, length(miss)))
    }
  }
  list(Q = Q, var = marg.var)
}
