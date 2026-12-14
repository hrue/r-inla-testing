################################################################################
#
# Benchmark the marginal toolbox: repository marginal.R versus marginal_new.R
# over the 1e4 real 43-point marginals of f(idx) in the Poisson fit, with
# identical() checks on every output.
#
################################################################################

## ----- Configuration ----------------------------------------------------------
suppressPackageStartupMessages(library(INLA))
out_dir <- "/private/tmp/claude-501/s/600391098748/scratchpad/audit/posterior-sampling"
repo_r <- "/Users/haziqj/GitHub/r-inla/.claude/worktrees/r-inla-speed-audit-42a1c5/rinla/R"
e_old <- new.env(parent = asNamespace("INLA"))
sys.source(file.path(repo_r, "marginal.R"), envir = e_old)
e_new <- new.env(parent = asNamespace("INLA"))
sys.source(file.path(repo_r, "marginal.R"), envir = e_new)
sys.source(file.path(out_dir, "marginal_new.R"), envir = e_new)
fit <- readRDS(file.path(out_dir, "fit_pois.rds"))
marg <- fit$marginals.random$idx
## a list-format marginal and one with an NA density value, for the checks
extra <- list(
  list(x = marg[[1]][, 1], y = marg[[1]][, 2]),
  { m <- marg[[2]]; m[5, 2] <- NA; m }
)

## ----- Helpers ----------------------------------------------------------------
cmp <- function(label, f_old, f_new, ms) {
  t_old <- system.time(r_old <- lapply(ms, f_old))[["elapsed"]]
  t_new <- system.time(r_new <- lapply(ms, f_new))[["elapsed"]]
  same <- identical(r_old, r_new) &&
    identical(lapply(extra, f_old), lapply(extra, f_new))
  cat(sprintf("%-28s n=%5d  old %7.2f s  new %6.2f s  ratio %5.1fx  identical=%s\n",
              label, length(ms), t_old, t_new, t_old / t_new, same))
}
expit <- function(x) exp(x) / (1 + exp(x))
invlogit <- function(x) inla.link.invlogit(x)

## ----- Benchmarks -------------------------------------------------------------
cmp("zmarginal", function(m) e_old$inla.zmarginal(m, silent = TRUE),
    function(m) e_new$inla.zmarginal(m, silent = TRUE), marg)
cmp("emarginal(x)", function(m) e_old$inla.emarginal(function(x) x, m),
    function(m) e_new$inla.emarginal(function(x) x, m), marg)
cmp("qmarginal(3 p)", function(m) e_old$inla.qmarginal(c(0.025, 0.5, 0.975), m),
    function(m) e_new$inla.qmarginal(c(0.025, 0.5, 0.975), m), marg)
cmp("dmarginal(200 x)", function(m) e_old$inla.dmarginal(seq(-2, 2, length.out = 200), m),
    function(m) e_new$inla.dmarginal(seq(-2, 2, length.out = 200), m), marg)
cmp("tmarginal(exp)", function(m) e_old$inla.tmarginal(exp, m),
    function(m) e_new$inla.tmarginal(exp, m), marg)
cmp("tmarginal(expit, same fn)", function(m) e_old$inla.tmarginal(expit, m),
    function(m) e_new$inla.tmarginal(expit, m), marg[1:2000])
cmp("tmarginal(inline closure)",
    function(m) e_old$inla.tmarginal(function(x) exp(x) / (1 + exp(x)), m),
    function(m) e_new$inla.tmarginal(function(x) exp(x) / (1 + exp(x)), m), marg[1:2000])
cmp("tmarginal(invlogit,numDeriv)", function(m) e_old$inla.tmarginal(invlogit, m),
    function(m) e_new$inla.tmarginal(invlogit, m), marg[1:100])
cmp("mmarginal", function(m) e_old$inla.mmarginal(m),
    function(m) e_new$inla.mmarginal(m), marg[1:3000])
