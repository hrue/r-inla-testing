## Which functions in the audit area differ between the installed INLA and the repo source
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/verify-graph-q-utils/common.R")
files <- c("scale.model.R", "pc-bym.R", "read.graph.R", "graph.matrix.R", "expand.dataframe.R",
           "coxph.R", "sm.R", "lincomb.R", "qinv.R", "qsolve.R", "qlogdet.R", "knmodels.R",
           "lattice2node.R", "os.R", "options.R")
ns <- asNamespace("INLA")
for (f in files) {
  e <- load_repo(f)
  for (nm in ls(e, all.names = TRUE)) {
    fe <- get(nm, e)
    if (!is.function(fe)) next
    if (!exists(nm, ns, inherits = FALSE)) { cat(f, nm, ": not in installed\n"); next }
    fi <- get(nm, ns)
    same <- identical(deparse(body(fe)), deparse(body(fi))) && identical(deparse(formals(fe)), deparse(formals(fi)))
    if (!same) cat(f, nm, ": DIFFERS\n")
  }
}
