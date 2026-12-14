source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/graph-q-utils/common.R")
e <- load_repo("hyper.R")
invisible(inla.models())
st <- function(expr, reps = 200) { expr <- substitute(expr); system.time(for (r in 1:reps) eval(expr), gcFirst = FALSE)[["elapsed"]] / reps * 1000 }
cat(sprintf("inla.set.hyper ms/call: iid %.2f, bym2 with user hyper %.2f, ar1 %.2f, gaussian family %.2f\n",
  st(e$inla.set.hyper("iid", "latent")),
  st(e$inla.set.hyper("bym2", "latent", hyper = list(prec = list(prior = "pc.prec", param = c(1, 0.01))))),
  st(e$inla.set.hyper("ar1", "latent")), st(e$inla.set.hyper("gaussian", "likelihood"))))
