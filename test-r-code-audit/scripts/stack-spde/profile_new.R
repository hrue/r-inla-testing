source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/stack-spde/setup.R")
e2 <- new.env(parent = asNamespace("INLA")); e2$e <- e
sys.source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/stack-spde/new_stack.R", envir = e2)
mesh <- make_mesh(5000)
n <- 2e5
set.seed(1); loc <- matrix(runif(2 * n), n, 2)
cat("fm_basis alone:", tm(fm_basis(mesh, loc = loc)), "\n")
cat("inla.spde.make.A:", tm(e$inla.spde.make.A(mesh, loc = loc)), "\n")
A0 <- fm_basis(mesh, loc = loc); A1 <- e$inla.spde.make.A(mesh, loc = loc)
cat("identical(fm_basis, make.A):", identical(A0, A1), class(A0), class(A1), "\n")
cat("A0[seq_len(n), ] subset:", tm(A0[seq_len(nrow(A0)), , drop = FALSE]), "\n")
cat("as dgT:", tm(inla.as.dgTMatrix(A0)), "\n")
sts <- make_stacks(mesh, n, compress = FALSE)
Rprof("prof_new.out", interval = 0.002)
for (i in 1:3) {
  s1 <- e$inla.stack(sts$obs, sts$pred, sts$field, compress = FALSE, remove.unused = FALSE)
  s2 <- e2$inla.stack.compress(s1)
}
Rprof(NULL)
s <- summaryRprof("prof_new.out")
print(head(s$by.total, 30))
