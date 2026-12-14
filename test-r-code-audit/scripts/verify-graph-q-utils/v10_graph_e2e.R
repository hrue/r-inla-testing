## Combined R-side graph handling time inside one bym2 inla() call
## (findings 3-6), installed functions vs the auditor's new_graph.R
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/verify-graph-q-utils/common.R")
args <- commandArgs(TRUE)
size <- as.numeric(args[1])
gtype <- args[2]  # matrix, ascii or binary
variant <- args[3]  # old or new
A <- rook(size, size)
n <- nrow(A)
graph <- switch(gtype,
  matrix = A,
  ascii = {f <- tempfile(); inla.write.graph(A, f, mode = "ascii"); f},
  binary = {f <- tempfile(); inla.write.graph(A, f, mode = "binary"); f})
ns <- asNamespace("INLA")
if (variant == "new") {
  e <- new.env(parent = ns)
  sys.source(file.path(aud, "new_graph.R"), envir = e)
  for (nm in c("inla.read.graph", "inla.add.graph.cc", "inla.write.graph", "inla.graph2matrix")) {
    assignInNamespace(nm, get(nm, e), "INLA")
  }
}
depth <- 0
tot <- 0
calls <- 0
for (nm in c("inla.read.graph", "inla.write.graph", "inla.graph2matrix", "inla.graph.size")) {
  local({
    f <- get(nm, ns)
    g <- function(...) {
      depth <<- depth + 1
      t <- system.time(r <- f(...))[["elapsed"]]
      depth <<- depth - 1
      if (depth == 0) {
        tot <<- tot + t
        calls <<- calls + 1
      }
      r
    }
    assignInNamespace(nm, g, "INLA")
  })
}
set.seed(2)
dat <- data.frame(id = seq_len(n), y = rpois(n, 5))
t <- el(r <- inla(y ~ 1 + f(id, model = "bym2", graph = graph), family = "poisson", data = dat,
                  control.inla = list(int.strategy = "eb")))
cat(sprintf("n=%d graph=%s %s: top-level graph calls %d, graph time %.3f s, inla() %.2f s\n",
            n, gtype, variant, calls, tot, t))
