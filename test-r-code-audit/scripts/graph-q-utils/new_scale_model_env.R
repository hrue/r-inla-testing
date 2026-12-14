## Proposed replacement for R/scale.model.R: inla.scale.model.internal
##  1. no sparse sub-assignment Q[i, i] <- QQ (Matrix replCmat4 is O(n^2)-ish):
##     components are disjoint blocks, so scaling block k by fac_k is a row
##     scaling of the triplets, and singletons get a unit diagonal
##  2. all components of size > 1 go to the binary in as few inla.qinv calls
##     as possible (block-diagonal matrix, block-local constraints), instead
##     of one shell-out (~0.17 s fixed cost) per component
inla.scale.model.internal <- function(Q, constr = NULL, eps = sqrt(.Machine$double.eps),
                                      max.batch.work = as.numeric(Sys.getenv("MBW", "2e7"))) {
    N <- nrow(Q)
    marg.var <- rep(0, N)
    Q <- inla.as.sparse(Q)
    g <- inla.read.graph(Q)
    nodes <- g$cc$nodes
    sizes <- lengths(nodes)
    multi <- which(sizes > 1L)
    single <- unlist(nodes[sizes == 1L], use.names = FALSE)
    marg.var[single] <- 1
    fac.node <- rep(1, N)
    dQ <- diag(Q)
    eeps <- if (is.null(constr)) 0 else eps

    ## constraint rows touching each component (zero rows dropped, as before)
    if (!is.null(constr)) {
        A.all <- as.matrix(constr$A)
        e.all <- as.numeric(constr$e)
    }
    nrow.k <- integer(length(multi))
    if (!is.null(constr)) {
        nrow.k <- vapply(multi, function(k) sum(rowSums(abs(A.all[, nodes[[k]], drop = FALSE])) != 0), 1L)
    }
    ## batches: cumulative (nodes x constraints) work kept below max.batch.work
    batch <- integer(length(multi))
    b <- 1L; n.acc <- 0; c.acc <- 0
    for (m in seq_along(multi)) {
        n.new <- n.acc + sizes[multi[m]]
        c.new <- c.acc + nrow.k[m]
        if (m > 1L && n.new * c.new > max.batch.work) {
            b <- b + 1L; n.new <- sizes[multi[m]]; c.new <- nrow.k[m]
        }
        batch[m] <- b; n.acc <- n.new; c.acc <- c.new
    }

    for (bb in unique(batch)) {
        ks <- multi[batch == bb]
        idx <- unlist(nodes[ks], use.names = FALSE)
        nb <- length(idx)
        pos <- split(seq_len(nb), rep(seq_along(ks), sizes[ks]))
        d.add <- rep(vapply(ks, function(k) max(dQ[nodes[[k]]]), 0.0), sizes[ks]) * eeps
        QQ <- Q[idx, idx, drop = FALSE]
        QQ <- QQ + Diagonal(nb, d.add)
        cconstr <- NULL
        if (!is.null(constr)) {
            rows <- list(); ee <- list()
            for (m in seq_along(ks)) {
                Ak <- A.all[, nodes[[ks[m]]], drop = FALSE]
                keep <- rowSums(abs(Ak)) != 0
                if (any(keep)) {
                    Ab <- matrix(0, sum(keep), nb)
                    Ab[, pos[[m]]] <- Ak[keep, , drop = FALSE]
                    rows[[length(rows) + 1L]] <- Ab
                    ee[[length(ee) + 1L]] <- e.all[keep]
                }
            }
            cconstr <- list(A = do.call(rbind, c(list(matrix(0, 0, nb)), rows)),
                            e = unlist(ee))
            if (is.null(cconstr$e)) cconstr$e <- numeric(0)
        }
        res <- inla.qinv(QQ, constr = cconstr)
        dg <- diag(res)
        for (m in seq_along(ks)) {
            v <- dg[pos[[m]]]
            fac <- exp(mean(log(v)))
            fac.node[nodes[[ks[m]]]] <- fac
            marg.var[nodes[[ks[m]]]] <- v / fac
        }
    }

    ## scale each component block; set singletons' diagonal to 1
    Q@x <- Q@x * fac.node[Q@i + 1L]
    if (length(single)) {
        is.s <- logical(N); is.s[single] <- TRUE
        on.diag <- (Q@i == Q@j) & is.s[Q@i + 1L]
        Q@x[on.diag] <- 1
        miss <- setdiff(single, Q@i[on.diag] + 1L)
        if (length(miss)) {
            Q@i <- c(Q@i, as.integer(miss - 1L))
            Q@j <- c(Q@j, as.integer(miss - 1L))
            Q@x <- c(Q@x, rep(1, length(miss)))
        }
    }
    return(list(Q = Q, var = marg.var))
}
