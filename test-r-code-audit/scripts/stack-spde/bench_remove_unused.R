source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/stack-spde/setup.R")
e2 <- new.env(parent = asNamespace("INLA")); e2$e <- e
sys.source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/stack-spde/new_stack.R", envir = e2)
mesh <- make_mesh(5000)
same <- function(a, b) identical(a$A, b$A) && identical(a$effects, b$effects) && identical(a$data, b$data)
for (n in c(5e4, 2e5)) {
  sts <- make_stacks(mesh, n, compress = FALSE)
  j <- e$inla.stack(sts$obs, sts$pred, sts$field, compress = FALSE, remove.unused = FALSE)
  ## make some columns unused: drop observations falling in a region
  r_old <- e$inla.stack.remove.unused(j); r_new <- e2$inla.stack.remove.unused(j)
  cmp(sprintf("remove.unused n=%g (A %dx%d)", n, nrow(j$A), ncol(j$A)),
      function() e$inla.stack.remove.unused(j), function() e2$inla.stack.remove.unused(j), same(r_old, r_new), reps = 5)
}
