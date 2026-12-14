## Benchmark: inla.scale.model.internal --- one inla.qinv process per connected
## component (current) versus one batched call on the block-diagonal matrix.
suppressMessages(library(INLA)); suppressMessages(library(Matrix))
inla.setOption(num.threads = "2:1")
R_DIR <- "/Users/haziqj/GitHub/r-inla/.claude/worktrees/r-inla-speed-audit-42a1c5/rinla/R/"
e <- new.env(parent = asNamespace("INLA"))
sys.source(paste0(R_DIR, "scale.model.R"), envir = e)
sys.source(paste0(R_DIR, "read.graph.R"), envir = e)
p <- new.env(parent = e)
p$inla.scale.model.internal <- function(Q, constr = NULL, eps = sqrt(.Machine$double.eps)) {
    marg.var <- rep(0, nrow(Q))
    Q <- inla.as.sparse(Q)
    g <- inla.read.graph(Q)
    nodes <- g$cc$nodes
    len <- lengths(nodes)
    multi <- which(len > 1L)
    fac <- rep(1, g$cc$n)
    if (length(multi) > 0L) {
        idx <- unlist(nodes[multi], use.names = FALSE)
        blk <- rep.int(seq_along(multi), len[multi])
        QQ <- Q[idx, idx, drop = FALSE]
        cconstr <- NULL
        eeps <- 0
        if (!is.null(constr)) {
            eeps <- eps
            rows <- list(); ee <- list()
            for (b in seq_along(multi)) {
                Ab <- constr$A[, nodes[[multi[b]]], drop = FALSE]
                keep <- which(rowSums(abs(Ab)) != 0)
                if (length(keep)) {
                    A.full <- matrix(0, length(keep), length(idx))
                    A.full[, blk == b] <- Ab[keep, , drop = FALSE]
                    rows[[length(rows) + 1L]] <- A.full
                    ee[[length(ee) + 1L]] <- constr$e[keep]
                }
            }
            if (length(rows)) cconstr <- list(A = do.call(rbind, rows), e = unlist(ee))
        }
        dmax <- tapply(diag(QQ), blk, max)
        res <- inla.qinv(QQ + Diagonal(length(idx), x = as.numeric(dmax[blk]) * eeps), constr = cconstr)
        dres <- diag(res)
        fb <- exp(tapply(log(dres), blk, mean))
        marg.var[idx] <- dres / fb[blk]
        fac[multi] <- fb
    }
    comp <- g$cc$id
    Q@x <- Q@x * fac[comp[Q@i + 1L]]
    single <- unlist(nodes[len == 1L], use.names = FALSE)
    if (length(single)) {
        Q[cbind(single, single)] <- 1
        marg.var[single] <- 1
    }
    return(list(Q = Q, var = marg.var))
}
environment(p$inla.scale.model.internal) <- p

path_block <- function(n) { i <- 1:(n - 1); sparseMatrix(i = c(i, i + 1), j = c(i + 1, i), x = 1, dims = c(n, n)) }
lattice_adj <- function(nr, nc) {
  n <- nr * nc; id <- matrix(seq_len(n), nr, nc)
  i <- c(id[-nr, ], id[, -nc]); j <- c(id[-1, ], id[, -1])
  sparseMatrix(i = c(i, j), j = c(j, i), x = 1, dims = c(n, n))
}
to_R <- function(G) { R <- -G; diag(R) <- 0; diag(R) <- -rowSums(R); R }
cases <- list(
  one_component_lattice_60x60 = to_R(lattice_adj(60, 60)),
  islands_5x200 = to_R(bdiag(lapply(1:5, function(b) path_block(200)))),
  islands_20x50 = to_R(bdiag(lapply(1:20, function(b) path_block(50)))),
  islands_20x50_plus_10_singletons = to_R(bdiag(c(lapply(1:20, function(b) path_block(50)), list(Matrix(0, 10, 10, sparse = TRUE)))))
)
res <- data.frame()
for (nm in names(cases)) {
  R <- cases[[nm]]; n <- nrow(R)
  ct <- list(A = matrix(1, 1, n), e = 0)  # as in inla.scale.model.bym.internal
  t1 <- system.time(a <- e$inla.scale.model.internal(R, constr = ct))[["elapsed"]]
  t2 <- system.time(b <- p$inla.scale.model.internal(R, constr = ct))[["elapsed"]]
  eqQ <- all.equal(as.matrix(a$Q), as.matrix(b$Q), tolerance = 1e-8)
  eqV <- all.equal(a$var, b$var, tolerance = 1e-8)
  maxrel <- max(abs(a$var - b$var) / pmax(abs(a$var), 1e-300))
  res <- rbind(res, data.frame(case = nm, n = n, ncc = inla.read.graph(R)$cc$n, cur = t1, new = t2,
                               speedup = round(t1 / t2, 1), Q_equal = isTRUE(eqQ), var_equal = isTRUE(eqV), max_rel_diff_var = signif(maxrel, 2),
                               class_same = identical(class(a$Q), class(b$Q))))
}
print(res)
