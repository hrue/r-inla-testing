## End-to-end share of inla.scale.model.internal in a bym2 inla() fit
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/verify-graph-q-utils/common.R")
args <- commandArgs(TRUE)
case <- args[1]
variant <- args[2]
A <- switch(case, g100 = rook(100, 100), islands = islands(20, 22, 50), g55 = rook(55, 55))
n <- nrow(A)
set.seed(2)
dat <- data.frame(id = seq_len(n), y = rpois(n, 5))
ns <- asNamespace("INLA")
orig <- get("inla.scale.model.internal", ns)
tsm <- 0
wrap <- function(fun) {
  force(fun)
  function(...) {
    t <- system.time(r <- fun(...))[["elapsed"]]
    tsm <<- tsm + t
    r
  }
}
if (variant == "old") {
  f <- orig
} else if (variant == "stepb") {
  e <- new.env(parent = ns)
  sys.source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/verify-graph-q-utils/stepb_only.R", envir = e)
  f <- e$inla.scale.model.internal
} else {
  e <- new.env(parent = ns)
  sys.source(file.path(aud, "new_scale_model.R"), envir = e)
  f <- e$inla.scale.model.internal
}
assignInNamespace("inla.scale.model.internal", wrap(f), "INLA")
t <- system.time(r <- inla(y ~ 1 + f(id, model = "bym2", graph = A), family = "poisson", data = dat,
                           control.inla = list(int.strategy = "eb")))
cat(sprintf("%s %s n=%d total %.2f s, scale.model %.2f s, Pre %.2f, phi mean %.6f\n", case, variant, n,
            t[["elapsed"]], tsm, r$cpu.used[["Pre"]], r$summary.hyperpar[2, "mean"]))
