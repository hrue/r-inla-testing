## summary.inla on a large fit: how much time is spent rounding data that is
## never printed (summary.linear.predictor, cpo/pit/failure vectors)?
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/graph-q-utils/common.R")
e <- load_repo("summary.R")
n <- 2e5
lp <- data.frame(mean = rnorm(n), sd = runif(n), `0.025quant` = rnorm(n), `0.5quant` = rnorm(n),
                 `0.975quant` = rnorm(n), mode = rnorm(n), kld = runif(n), check.names = FALSE)
rownames(lp) <- sprintf("Predictor.%06d", seq_len(n))
obj <- list(call = quote(inla(y ~ 1)), cpu.used = c(Pre = 1, Running = 2, Post = 3, Total = 6),
            summary.fixed = data.frame(mean = 1, sd = 1), summary.linear.predictor = lp,
            summary.fitted.values = lp,
            cpo = list(cpo = runif(n), pit = runif(n), failure = numeric(n)), family = "gaussian")
class(obj) <- "inla"
st <- function(expr) system.time(expr, gcFirst = FALSE)[["elapsed"]]
t0 <- min(replicate(5, st(s0 <- e$summary.inla(obj))))
cat(sprintf("summary.inla with n = %d predictor rows: %.3f s\n", n, t0))
obj2 <- obj; obj2$summary.linear.predictor <- lp[1, ]; obj2$cpo <- lapply(obj$cpo, head, 1)
t1 <- min(replicate(5, st(s1 <- e$summary.inla(obj2))))
cat(sprintf("same object but with 1-row linear predictor / cpo: %.3f s\n", t1))
s0 <- e$summary.inla(obj); cat("object.size of summary:", format(object.size(s0), units = "MB"), "\n")
