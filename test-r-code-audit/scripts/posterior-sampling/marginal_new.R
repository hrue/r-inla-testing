################################################################################
#
# Proposed faster marginal toolbox. Same results as R/marginal.R (checked with
# identical() in 08_bench_marginal.R). Changes:
#   1. inla.dmarginal: vectorised spline evaluation instead of a scalar loop.
#   2. internal *.sf helpers take a precomputed inla.sfmarginal() so a single
#      inla.smarginal() fit is shared (tmarginal used 3, zmarginal 2, and
#      mmarginal about 25 smarginal fits per call).
#   3. inla.deriv.func: cache the last Deriv::Deriv() result per function
#      object, and call numDeriv::grad() once on the whole vector (it already
#      handles element-wise functions column by column).
# Must be sys.source()d after the repository marginal.R into an environment
# whose parent is asNamespace("INLA").
#
################################################################################

`inla.dmarginal.sf` <- function(x, f, log = FALSE) {
    if (anyNA(x)) {
        stop("missing value where TRUE/FALSE needed")
    }
    d <- rep(if (log) -Inf else 0.0, length(x))
    inr <- which(x >= f[["range"]][[1L]] & x <= f[["range"]][[2L]])
    if (length(inr) > 0L) {
        v <- f[["fun"]](x[inr])
        d[inr] <- if (log) v else exp(v)
    }
    return(d)
}

`inla.dmarginal` <- function(x, marginal, log = FALSE) {
    return(inla.dmarginal.sf(x, inla.sfmarginal(inla.smarginal(marginal)), log = log))
}

`inla.qmarginal.sf` <- function(p, f, len = 2048L) {
    xx <- seq(f[["range"]][[1L]], f[["range"]][[2L]], length.out = len)
    d <- cumsum(exp(f[["fun"]](xx)))
    d <- d / d[length(d)]
    eps <- .Machine[["double.eps"]] * 1000.0
    for (val in c(0.0, 1.0)) {
        is.val <- which(abs(d - val) <= eps)
        if (length(is.val) > 1L) {
            is.val <- is.val[-1L]
            d <- d[-is.val]
            xx <- xx[-is.val]
        }
    }
    fq <- splinefun(d, xx, method = "hyman")
    n <- length(p)
    pp <- pmin(pmax(p, rep(0.0, n)), rep(1.0, n))
    return(fq(pp))
}

`inla.qmarginal` <- function(p, marginal, len = 2048L) {
    return(inla.qmarginal.sf(p, inla.sfmarginal(inla.smarginal(marginal)), len = len))
}

`inla.emarginal.sm` <- function(fun, xx, ...) {
    ## body of inla.emarginal() after the inla.smarginal() call
    n <- length(xx[["x"]])
    if (n %% 2L == 0L) {
        n <- n - 1L
        xx[["x"]] <- xx[["x"]][1L:n]
        xx[["y"]] <- xx[["y"]][1L:n]
    }
    i.0 <- c(1L, n)
    i.4 <- seq(2L, n - 1L, by = 2L)
    i.2 <- seq(3L, n - 2L, by = 2L)
    dx <- diff(xx[["x"]])
    dx <- 0.5 * (c(dx, 0.0) + c(0.0, dx))
    fun <- match.fun(fun)
    ff <- fun(xx[["x"]][1L:n], ...) * xx[["y"]][1L:n] * dx
    nf <- length(ff) %/% n
    e <- numeric(nf)
    off <- 0L
    for (i in 1L:nf) {
        e[i] <- sum(sum(ff[i.0 + off]) + 4.0 * sum(ff[i.4 + off]) + 2.0 * sum(ff[i.2 + off]))
        off <- off + n
    }
    ff <- dx * xx[["y"]][1L:n]
    e.1 <- sum(sum(ff[i.0]) + 4.0 * sum(ff[i.4]) + 2.0 * sum(ff[i.2]))
    return(e / e.1)
}

`inla.emarginal` <- function(fun, marginal, ...) {
    return(inla.emarginal.sm(fun, inla.smarginal(marginal), ...))
}

`inla.zmarginal` <- function(marginal, silent = FALSE) {
    stopifnot(inla.is.marginal(marginal))
    sm <- inla.smarginal(marginal)
    m <- inla.emarginal.sm(function(xx) c(xx, xx^2L), sm)
    q <- inla.qmarginal.sf(c(0.025, 0.25, 0.5, 0.75, 0.975), inla.sfmarginal(sm))
    s <- sqrt(max(0.0, m[[2L]] - m[[1L]]^2L))
    if (!silent) {
        cat("Mean           ", format(m[[1L]], digits = 6L), "\n")
        cat("Stdev          ", format(s, digits = 6L), "\n")
        cat("Quantile  0.025", format(q[[1L]], digits = 6L), "\n")
        cat("Quantile  0.25 ", format(q[[2L]], digits = 6L), "\n")
        cat("Quantile  0.5  ", format(q[[3L]], digits = 6L), "\n")
        cat("Quantile  0.75 ", format(q[[4L]], digits = 6L), "\n")
        cat("Quantile  0.975", format(q[[5L]], digits = 6L), "\n")
    }
    return(invisible(list(
        mean = m[[1L]], sd = s, "quant0.025" = q[[1L]],
        "quant0.25" = q[[2L]], "quant0.5" = q[[3L]], "quant0.75" = q[[4L]], "quant0.975" = q[[5L]]
    )))
}

`inla.mmarginal` <- function(marginal) {
    f <- inla.sfmarginal(inla.smarginal(marginal))
    p <- seq(0.01, 0.99, by = 0.01)
    n <- length(p)
    x <- inla.qmarginal.sf(p, f)
    d <- inla.dmarginal.sf(x, f, log = TRUE)
    idx <- which.max(d)
    res <- optimize(
        f = function(x) inla.dmarginal.sf(x, f, log = TRUE),
        interval = c(x[max(1L, idx - 1L)], x[min(n, idx + 1L)]),
        maximum = TRUE
    )
    return(res[["maximum"]])
}

`inla.deriv.func` <- function(fun,
                              step.size = .Machine[["double.eps"]]^(1.0 / 4.0)) {
    func <- match.fun(fun)
    envir <- inla.get.inlaEnv()
    cache <- if (exists("deriv.func.cache", envir = envir)) get("deriv.func.cache", envir = envir)
    if (!is.null(cache) && identical(cache$step.size, step.size) && identical(cache$fun, func)) {
        return(cache$fd)
    }
    fd <- NULL
    if (inla.require("Deriv")) {
        fd <- try(Deriv::Deriv(func, names(formals(func))[[1L]]), silent = TRUE)
        if (inherits(fd, "try-error")) {
            fd <- NULL
        }
    }
    if (is.null(fd)) {
        if (inla.require("numDeriv")) {
            fd <- function(x) {
                ## grad() works column by column when func is element-wise
                if (length(func(x)) == length(x)) {
                    numDeriv::grad(func, x)
                } else {
                    unlist(lapply(x, function(xi) numDeriv::grad(func, xi)))
                }
            }
        } else {
            fd <- function(x) {
                ((-func(x + 2.0 * step.size) + 8.0 * func(x + step.size) -
                    8.0 * func(x - step.size) + func(x - 2.0 * step.size)) / (12.0 * step.size))
            }
        }
    }
    assign("deriv.func.cache", list(fun = func, fd = fd, step.size = step.size), envir = envir)
    return(fd)
}

`inla.tmarginal` <- function(fun, marginal, n = 2048L,
                             h.diff = .Machine[["double.eps"]]^(1.0 / 3.0),
                             method = c("quantile", "linear")) {
    ff <- match.fun(fun)
    is.mat <- is.matrix(marginal)
    m <- inla.smarginal(marginal)
    r <- range(m[["x"]])
    f <- inla.sfmarginal(m)

    method <- match.arg(method)
    if (inla.strcasecmp(method, "quantile")) {
        x <- inla.qmarginal.sf((1L:n) / (n + 1.0), f)
    } else if (inla.strcasecmp(method, "linear")) {
        x <- seq(r[[1L]], r[[2L]], length.out = n)
    } else {
        stop("unknown method")
    }
    xx <- ff(x)

    fd <- inla.deriv.func(ff)
    log.dens <- inla.dmarginal.sf(x, f, log = FALSE) / abs(fd(x))

    if (xx[[1L]] > xx[n]) {
        xx[1L:n] <- xx[n:1L]
        log.dens[1L:n] <- log.dens[n:1L]
    }
    if (is.mat) {
        ret <- cbind(x = xx, y = log.dens)
    } else {
        ret <- list(x = xx, y = log.dens)
    }
    return(ret)
}
