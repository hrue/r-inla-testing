source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/stack-spde/setup.R")
mesh <- make_mesh(5000)
n <- 2e5
set.seed(1); loc <- matrix(runif(2 * n), n, 2)
block <- sort(sample.int(n / 10, n, replace = TRUE))
w <- runif(n)
A <- fm_basis(mesh, loc = loc)
for (rs in c("none", "count", "weights", "sum")) {
  Rprof("prof_block.out", interval = 0.002)
  r <- e$inla.spde.make.block.A(A, block, weights = w, rescale = rs)
  Rprof(NULL)
  cat(rs, ": total", tm(e$inla.spde.make.block.A(A, block, weights = w, rescale = rs)), "\n")
  print(head(summaryRprof("prof_block.out")$by.total, 8))
}
## component: the [block] indexing of a sparse column matrix
N <- length(block); n.block <- max(block)
x <- rowSums(A) * w
old_sums <- function() (sparseMatrix(i = block, j = rep(1L, N), x = x, dims = c(n.block, 1L)))[block]
new_sums <- function() {
  s <- numeric(n.block)
  rs <- rowsum(x, block, reorder = TRUE)
  s[as.integer(rownames(rs))] <- rs[, 1]
  s[block]
}
new_sums2 <- function() {
  ## sum per block via tabulate-like accumulation in C (vapply-free)
  s <- as.vector(sparseMatrix(i = block, j = rep(1L, N), x = x, dims = c(n.block, 1L)))
  s[block]
}
cat("old [block]:", tm(old_sums()), " rowsum:", tm(new_sums()), " as.vector then index:", tm(new_sums2()), "\n")
cat("all.equal rowsum:", isTRUE(all.equal(old_sums(), new_sums())), " identical as.vector:", identical(old_sums(), new_sums2()), "\n")
