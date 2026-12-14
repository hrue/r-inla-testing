source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/antipattern-sweep/load_repo.R")
e <- compile_env(load_repo())
library(microbenchmark)
n <- 1000
i <- c(1L, n, 2L:(n - 1L), 1L:(n - 1L)); j <- c(1L, n, 2L:(n - 1L), 2L:n)
QT <- sparseMatrix(i = i, j = j, x = runif(length(i)), repr = "T")
QC <- as(QT, "CsparseMatrix")
## Single-step alternative using the C-level coercers
alt <- function(A) {
  if (!inherits(A, "Matrix")) A <- as(A, "Matrix")
  if (is(A, "dgTMatrix")) return(as(as(A, "CsparseMatrix"), "TsparseMatrix"))
  as(as(as(as(A, "dMatrix"), "generalMatrix"), "CsparseMatrix"), "TsparseMatrix")
}
stopifnot(identical(e$inla.as.sparse(QT), alt(QT)), identical(e$inla.as.sparse(QC), alt(QC)))
print(summary(microbenchmark(cur_T = e$inla.as.sparse(QT), alt_T = alt(QT), cur_C = e$inla.as.sparse(QC), alt_C = alt(QC), times = 300), unit = "us")[, c("expr","median")])
## rgeneric wrapper on the AR1 example, Q command
model <- e$inla.rgeneric.define(e$inla.rgeneric.ar1.model, n = 1000, optimize = FALSE)
mf <- model$f$rgeneric
print(summary(microbenchmark(wrapperQ = e$inla.rgeneric.wrapper("Q", mf, theta = c(1, 0.5)),
                  wrapperLP = e$inla.rgeneric.wrapper("log.prior", mf, theta = c(1, 0.5)),
                  rawQ = mf$definition("Q", theta = c(1, 0.5)), times = 300), unit = "us")[, c("expr","median")])
