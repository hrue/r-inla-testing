## Verify finding 1: sub-assignment Q[i, i] <- QQ and per-component qinv in
## inla.scale.model.internal
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/verify-graph-q-utils/common.R")
old <- load_repo(c("read.graph.R", "scale.model.R"))

## my own step (b) only: same loop and same qinv calls, no sub-assignment
step_b <- function(Q, constr = NULL, eps = sqrt(.Machine$double.eps)) {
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
environment(step_b) <- old

cmp <- function(r0, r1) {
  C0 <- as(as(r0$Q, "CsparseMatrix"), "generalMatrix")
  C1 <- as(as(r1$Q, "CsparseMatrix"), "generalMatrix")
  c(
    cls0 = class(r0$Q)[1], cls1 = class(r1$Q)[1],
    same_pattern = identical(C0@i, C1@i) && identical(C0@p, C1@p),
    x_identical = identical(C0@x, C1@x),
    var_identical = identical(r0$var, r1$var),
    max_rel_x = signif(max(abs(C0@x - C1@x) / pmax(abs(C0@x), 1e-300)), 3),
    max_rel_var = signif(max(abs(r0$var - r1$var) / abs(r0$var)), 3)
  )
}

args <- commandArgs(TRUE)
what <- if (length(args)) args[1] else "subassign"

if (what == "subassign") {
  ## cost of the single statement Q[i, i] <- QQ for one connected component,
  ## versus the qinv itself
  for (m in c(55, 100, 200, 316)) {
    A <- rook(m, m)
    Q <- inla.as.sparse(Diagonal(nrow(A), rowSums(A)) - A)
    i <- seq_len(nrow(Q))
    QQ <- 1.1 * Q[i, i, drop = FALSE]
    t_sub <- el({Q2 <- Q; Q2[i, i] <- QQ})
    t_qinv <- el(inla.qinv(Q + Diagonal(nrow(Q)) * 4 * 1e-8,
                           constr = list(A = matrix(1, 1, nrow(Q)), e = 0)))
    t_rg <- el(old$inla.read.graph(Q))
    cat(sprintf("n=%6d  Q[i,i]<-QQ %.3f s   qinv %.3f s   old read.graph %.3f s   class after %s\n",
                nrow(Q), t_sub, t_qinv, t_rg, class(Q2)[1]))
  }
}

if (what == "full") {
  for (case in c("g55", "g100", "g200", "islands", "islands_few")) {
    A <- switch(case,
      g55 = rook(55, 55), g100 = rook(100, 100), g200 = rook(200, 200),
      islands = islands(20, 22, 50),
      islands_few = islands(4, 30, 5))
    Q <- Diagonal(nrow(A), rowSums(A)) - A
    constr <- list(A = matrix(1, 1, nrow(Q)), e = 0)
    t0 <- el(r0 <- old$inla.scale.model.internal(Q, constr = constr))
    t1 <- el(r1 <- step_b(Q, constr = constr))
    cat(sprintf("%-12s n=%6d old %.2f s  step-b-only (old read.graph) %.2f s  ratio %.2f\n",
                case, nrow(Q), t0, t1, t0 / t1))
    print(cmp(r0, r1))
  }
}

if (what == "batched") {
  newb <- load_repo(c("read.graph.R", "scale.model.R"),
                    extra = file.path(aud, "new_scale_model.R"))
  for (case in c("islands", "islands_few")) {
    A <- switch(case, islands = islands(20, 22, 50), islands_few = islands(4, 30, 5))
    Q <- Diagonal(nrow(A), rowSums(A)) - A
    constr <- list(A = matrix(1, 1, nrow(Q)), e = 0)
    t0 <- el(r0 <- old$inla.scale.model.internal(Q, constr = constr))
    t1 <- el(r1 <- newb$inla.scale.model.internal(Q, constr = constr))
    cat(sprintf("%-12s old %.2f s  batched (old read.graph) %.2f s  ratio %.1f\n", case, t0, t1, t0 / t1))
    print(cmp(r0, r1))
  }
  ## no constraints (eps = 0) and non-singular Q with 3 components (doc example)
  g <- inla.read.graph("6 1 2 2 3 2 2 1 3 3 2 1 2 4 1 5 5 1 4 6 0")
  Q <- -inla.graph2matrix(g); diag(Q) <- 0; diag(Q) <- -rowSums(Q); diag(Q) <- diag(Q) + 1
  r0 <- old$inla.scale.model.internal(Q)
  r1 <- newb$inla.scale.model.internal(Q)
  r2 <- step_b(Q)
  cat("doc example, no constr\n"); print(cmp(r0, r1)); print(cmp(r0, r2))
  Q <- -inla.graph2matrix(g); diag(Q) <- 0; diag(Q) <- -rowSums(Q)
  cst <- list(A = matrix(1, 1, 6), e = 0)
  r0 <- old$inla.scale.model.internal(Q, constr = cst)
  r1 <- newb$inla.scale.model.internal(Q, constr = cst)
  r2 <- step_b(Q, constr = cst)
  cat("doc example, constr\n"); print(cmp(r0, r1)); print(cmp(r0, r2))
  ## a constraint that is all-zero on one component and a constraint with e != 0
  cst <- list(A = rbind(c(1, 1, 1, 0, 0, 0), c(0, 0, 0, 1, 1, 0)), e = c(0, 0))
  r0 <- old$inla.scale.model.internal(Q, constr = cst)
  r1 <- newb$inla.scale.model.internal(Q, constr = cst)
  r2 <- step_b(Q, constr = cst)
  cat("doc example, block constr\n"); print(cmp(r0, r1)); print(cmp(r0, r2))
}
