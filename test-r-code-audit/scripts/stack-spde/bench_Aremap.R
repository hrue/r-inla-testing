source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/stack-spde/setup.R")
e2 <- new.env(parent = asNamespace("INLA")); e2$e <- e
sys.source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/stack-spde/new_stack.R", envir = e2)
mesh <- make_mesh(5000)
sts <- make_stacks(mesh, 2e5, compress = FALSE)
j <- e$inla.stack(sts$obs, sts$pred, sts$field, compress = FALSE, remove.unused = FALSE)
first <- e2$inla.stack.row.first(j$effects$data)
keep <- first == seq_along(first); index.new <- cumsum(keep)[first]; ncol.A <- sum(keep)
via_T <- function() { A <- inla.as.dgTMatrix(j$A); sparseMatrix(i = A@i + 1L, j = index.new[A@j + 1L], x = A@x, dims = c(nrow(A), ncol.A)) }
via_P <- function() {
  A <- as(as(as(j$A, "dMatrix"), "generalMatrix"), "CsparseMatrix")
  P <- sparseMatrix(i = seq_along(index.new), j = index.new, x = 1, dims = c(length(index.new), ncol.A))
  A %*% P
}
cmp("A column remap at 2e5 rows (T+sparseMatrix vs A %*% P)", via_T, via_P, identical(via_T(), via_P()), reps = 5)
cat("all.equal:", isTRUE(all.equal(via_T(), via_P())), "\n")
