## Benchmark: inla.ffield.section() writes Cmatrix twice (sections.R:757-767 and
## sections.R:878-888, identical blocks), i.e. two inla.as.dgTMatrix() conversions,
## two files and two 'Cmatrix =' lines. Measure the cost of one redundant write and
## confirm with a real inla() pre phase that two Cmatrix files are written.
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/write-input/common.R")
e <- load_repo()
k <- 300; nr <- k * k
Q1 <- INLA:::inla.rw(k, order = 2, sparse = TRUE)
Cm <- kronecker(Diagonal(k), Q1) + kronecker(Q1, Diagonal(k)) + Diagonal(nr, 1e-3)
for (Cin in list(general = as(as(Cm, "generalMatrix"), "CsparseMatrix"), symmetric = forceSymmetric(Cm))) {
  f <- tempfile(tmpdir = wd_root)
  t <- median(replicate(5, system.time(e$inla.write.fmesher.file(Cin, filename = f))[["elapsed"]]))
  cat(sprintf("Cmatrix %d x %d (%s, %d stored nnz): one write %.3f s, file %.1f MB -> wasted per f() term\n",
              nr, nr, class(Cin), length(Cin@x), t, file.info(f)$size / 2^20))
  unlink(f)
}
n <- 2e4; set.seed(1)
dat <- data.frame(y = rnorm(n), idx = sample(nr, n, TRUE))
wd <- fresh_wd()
t <- system.time(e$inla(y ~ f(idx, model = "generic0", Cmatrix = Cm), data = dat, inla.call = "", working.directory = wd, keep = TRUE))
ini <- readLines(file.path(wd, "inla.model", "Model.ini"))
cat("Cmatrix lines in Model.ini:\n"); cat(grep("^Cmatrix", ini, value = TRUE), sep = "\n")
cat("pre phase:", t[3], "s\n")
unlink(wd, recursive = TRUE)
