## Where does the time go in the R-side preprocessing of a bym2 term? The
## pc prior on phi is computed in R (sections.R -> inla.pc.bym.phi). The
## installed binary lacks '-m qlogdet', so time the steps before qlogdet.
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/graph-q-utils/common.R")
args <- commandArgs(TRUE)
nn <- as.integer(args[1]); drop <- as.numeric(args[2])
A <- grid_adj(nn, nn, drop = drop)
g <- inla.read.graph(A)
cat("n =", nrow(A), "ncc =", g$cc$n, " ncc(size>1) =", sum(lengths(g$cc$nodes) > 1), "\n")
e <- load_repo(c("read.graph.R", "graph.matrix.R", "scale.model.R", "pc-bym.R", "qinv.R"))
nq <- 0L; tq <- 0
qinv0 <- e$inla.qinv
e$inla.qinv <- function(...) { nq <<- nq + 1L; t <- system.time(r <- qinv0(...), gcFirst = FALSE)[["elapsed"]]; tq <<- tq + t; r }
Rprof(tf <- tempfile(), interval = 0.01)
t <- system.time({
  Q <- e$inla.pc.bym.Q(A)
  rc <- e$inla.bym.constr.internal(Q, adjust.for.con.comp = TRUE)
  rs <- e$inla.scale.model.bym.internal(Q, adjust.for.con.comp = TRUE)
})
Rprof(NULL)
cat("pc.bym.Q + bym.constr + scale.model.bym elapsed:", t[["elapsed"]], " qinv calls:", nq, " time in qinv:", tq, "\n")
s <- summaryRprof(tf)$by.total
print(head(s[, c("total.time", "self.time")], 22))
