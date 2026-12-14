source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/antipattern-sweep/load_repo.R")
inla.setOption(num.threads = "2:1")
e <- load_repo()
ns <- asNamespace("INLA")
cat("installed scale.model.internal identical:", identical(deparse(ns$inla.scale.model.internal), deparse(e$inla.scale.model.internal)), "\n")
icar_lattice <- function(nr, nc) {
  N <- nr * nc; id <- matrix(1:N, nr, nc)
  i <- c(id[-nr, ], id[, -nc]); j <- c(id[-1, ], id[, -1])
  W <- sparseMatrix(i = c(i, j), j = c(j, i), x = 1, dims = c(N, N)); Q <- -W; diag(Q) <- rowSums(W); Q
}
islands <- function(k, nr, nc, nsingle = 0) {
  Q <- bdiag(c(replicate(k, icar_lattice(nr, nc), simplify = FALSE), if (nsingle) list(Diagonal(nsingle, 0))))
  set.seed(2); p <- sample(nrow(Q)); as(Q[p, p], "CsparseMatrix")
}
new_scale <- function(Q, constr = NULL, eps = sqrt(.Machine$double.eps)) {
  Q <- inla.as.sparse(Q)
  g <- inla.read.graph(Q)
  ncc <- g$cc$n
  if (ncc == 1L) return(e$inla.scale.model.internal(Q, constr, eps))
  n.all <- nrow(Q); marg.var <- rep(0, n.all)
  len <- lengths(g$cc$nodes)
  multi <- which(len > 1L); single <- unlist(g$cc$nodes[len == 1L])
  fac <- rep(1, ncc)
  if (length(multi)) {
    idx <- unlist(g$cc$nodes[multi]); blk <- rep.int(seq_along(multi), len[multi])
    QQ <- Q[idx, idx, drop = FALSE]
    dq <- diag(QQ)
    if (!is.null(constr)) {
      rows <- list(); ee <- numeric()
      for (b in seq_along(multi)) {
        cols <- which(blk == b)
        Ab <- constr$A[, idx[cols], drop = FALSE]
        nz <- which(rowSums(abs(Ab)) != 0)
        if (length(nz)) {
          M <- matrix(0, length(nz), length(idx)); M[, cols] <- Ab[nz, , drop = FALSE]
          rows[[length(rows) + 1]] <- M; ee <- c(ee, constr$e[nz])
        }
      }
      cconstr <- list(A = do.call(rbind, rows), e = ee)
      jit <- tapply(dq, blk, max)[blk] * eps
    } else { cconstr <- NULL; jit <- 0 * dq }
    res <- inla.qinv(QQ + Diagonal(x = as.numeric(jit)), constr = cconstr)
    dres <- diag(res)
    fb <- exp(tapply(log(dres), blk, mean))
    marg.var[idx] <- dres / fb[blk]
    fac[multi] <- fb
  }
  Q@x <- Q@x * fac[g$cc$id[Q@i + 1L]]
  if (length(single)) { Q[cbind(single, single)] <- 1; marg.var[single] <- 1 }
  list(Q = Q, var = marg.var)
}
environment(new_scale) <- e
for (cs in list(c(1, 60, 60, 0), c(5, 10, 20, 0), c(20, 5, 10, 0), c(20, 5, 10, 10))) {
  Q <- islands(cs[1], cs[2], cs[3], cs[4]); n <- nrow(Q)
  constr <- list(A = matrix(1, 1, n), e = 0)
  t1 <- system.time(r1 <- e$inla.scale.model.internal(Q, constr))[[3]]
  t2 <- system.time(r2 <- new_scale(Q, constr))[[3]]
  cat(sprintf("k=%d size=%dx%d single=%d: old %.2f s new %.2f s (x%.1f) | class old %s new %s | Q all.equal %s | var maxrel %.1e\n",
    cs[1], cs[2], cs[3], cs[4], t1, t2, t1 / t2, class(r1$Q), class(r2$Q),
    isTRUE(all.equal(as.matrix(r1$Q), as.matrix(r2$Q), tolerance = 1e-8)), max(abs(r1$var - r2$var) / abs(r1$var))))
}
## no-constraint case with non-singular blocks
Q <- islands(5, 10, 10, 0); Q <- Q + Diagonal(nrow(Q))
t1 <- system.time(r1 <- e$inla.scale.model.internal(Q))[[3]]; t2 <- system.time(r2 <- new_scale(Q))[[3]]
cat(sprintf("noconstr: old %.2f new %.2f equal %s maxrel %.1e\n", t1, t2, isTRUE(all.equal(as.matrix(r1$Q), as.matrix(r2$Q), tolerance = 1e-8)), max(abs(r1$var - r2$var) / r1$var)))
