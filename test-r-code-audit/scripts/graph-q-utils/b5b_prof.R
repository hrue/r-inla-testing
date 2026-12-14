## End-to-end: inla() with a bym2 term (default pc prior on phi, which makes
## sections.R call inla.pc.bym.phi -> inla.scale.model.internal in R).
## Run with arg "old" (installed code) or "new" (proposed graph + scale.model
## functions injected into the INLA namespace).
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/graph-q-utils/common.R")
args <- commandArgs(TRUE)
which <- args[1]; case <- args[2]
islands <- function(k, m, s) {
  blocks <- lapply(seq_len(k), function(b) grid_adj(m, m, seed = b))
  as(bdiag(c(blocks, list(Matrix(0, s, s)))), "CsparseMatrix")
}
A <- switch(case, "grid1e4" = grid_adj(100, 100), "islands" = islands(20, 22, 50),
            "grid4e4" = grid_adj(200, 200))
if (which == "new") {
  e <- new.env(parent = asNamespace("INLA"))
  sys.source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/graph-q-utils/new_graph.R", envir = e)
  sys.source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/graph-q-utils/new_scale_model.R", envir = e)
  for (f in c("inla.read.graph", "inla.add.graph.cc", "inla.write.graph",
              "inla.graph2matrix", "inla.scale.model.internal")) {
    assignInNamespace(f, get(f, e), "INLA")
  }
}
set.seed(1)
n <- nrow(A)
dat <- data.frame(y = rpois(n, 5), id = seq_len(n))
Rprof(tf <- tempfile(), interval = 0.01); t <- system.time(r <- inla(y ~ 1 + f(id, model = "bym2", graph = A), family = "poisson", data = dat,
                           control.inla = list(int.strategy = "eb")), gcFirst = FALSE); Rprof(NULL); print(head(summaryRprof(tf)$by.total[, 1:2], 40))
cat(sprintf("%s %s: elapsed %.2f s; cpu.used Pre %.2f Running %.2f Post %.2f; phi mean %.6f\n",
            which, case, t[["elapsed"]], r$cpu.used[["Pre"]], r$cpu.used[["Running"]], r$cpu.used[["Post"]],
            r$summary.hyperpar[2, "mean"]))
