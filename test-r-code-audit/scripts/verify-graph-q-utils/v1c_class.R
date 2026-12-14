## Does the class of the scaled Q (dgCMatrix vs dgTMatrix) change the pc prior table?
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/verify-graph-q-utils/common.R")
A <- rook(100, 100)
ns <- asNamespace("INLA")
orig <- get("inla.scale.model.internal", ns)
e <- new.env(parent = ns)
sys.source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/verify-graph-q-utils/stepb_only.R", envir = e)
sb <- e$inla.scale.model.internal
sbC <- function(...) { r <- sb(...); r$Q <- as(r$Q, "CsparseMatrix"); r }
run <- function(f) {
  assignInNamespace("inla.scale.model.internal", f, "INLA")
  INLA:::inla.pc.bym.phi(graph = A, u = 0.5, alpha = 0.5, return.as.table = TRUE)
}
p0 <- run(orig); p0b <- run(orig); p1 <- run(sb); p2 <- run(sbC)
cat("old vs old again identical:", identical(p0, p0b), "\n")
cat("old vs stepb (dgT) identical:", identical(p0, p1), "\n")
cat("old vs stepb coerced to dgC identical:", identical(p0, p2), "\n")
num <- function(p) as.numeric(strsplit(sub("table: ", "", p), " ")[[1]][-1])
cat("max abs diff old vs stepb:", max(abs(num(p0) - num(p1)), na.rm = TRUE), "\n")
