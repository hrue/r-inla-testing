source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/graph-q-utils/common.R")
e <- load_repo(c("read.graph.R", "graph.matrix.R", "scale.model.R", "expand.dataframe.R", "coxph.R", "utils.R", "qinv.R", "qsolve.R", "summary.R"))
ns <- asNamespace("INLA")
for (f in c("inla.read.graph", "inla.add.graph.cc", "inla.write.graph", "inla.graph2matrix", "inla.scale.model.internal",
            "inla.expand.dataframe.1", "inla.expand.dataframe.2", "inla.get.poisson.data.1", "inla.get.poisson.data.2", "inla.coxph",
            "inla.writeLines", "inla.readLines", "inla.qinv", "summary.inla")) {
  same <- identical(deparse(get(f, ns)), deparse(get(f, e)))
  cat(f, ":", same, "\n")
}
