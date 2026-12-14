## Benchmark: id-names I/O (inla.writeLines / inla.readLines, used for every
## f() term whose covariate is a factor or character), inla.lattice2node
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/graph-q-utils/common.R")
old <- load_repo(c("utils.R", "lattice2node.R"))
new <- load_repo(c("utils.R", "lattice2node.R"))
sys.source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/graph-q-utils/new_misc.R", envir = new)
st <- function(expr) system.time(expr, gcFirst = FALSE)[["elapsed"]]
out <- NULL
for (n in c(1e4, 1e5)) {
  nm <- paste0("county_", sprintf("%06d", sample.int(n)))
  nm[1:3] <- c("Ålesund", "", "naïve café")  # multibyte and empty
  f0 <- tempfile(); f1 <- tempfile()
  t0 <- st(old$inla.writeLines(f0, nm)); t1 <- st(new$inla.writeLines(f1, nm))
  stopifnot(identical(unname(tools::md5sum(f0)), unname(tools::md5sum(f1))))
  out <- rbind(out, data.frame(what = "inla.writeLines", n = n, old = t0, new = t1, check = "byte-identical"))
  t0 <- st(r0 <- old$inla.readLines(f0)); t1 <- st(r1 <- new$inla.readLines(f0))
  stopifnot(identical(r0, r1), identical(r0, nm))
  out <- rbind(out, data.frame(what = "inla.readLines", n = n, old = t0, new = t1, check = "identical"))
}
for (m in c(200, 1000)) {
  ir <- rep(1:m, m); ic <- rep(1:m, each = m)
  t0 <- st(a0 <- old$inla.lattice2node(ir, ic, m, m)); t1 <- st(a1 <- new$inla.lattice2node(ir, ic, m, m))
  stopifnot(identical(a0, a1))
  out <- rbind(out, data.frame(what = "inla.lattice2node (paired vectors)", n = m * m, old = t0, new = t1, check = "identical"))
  t0 <- st(b0 <- old$inla.lattice2node.mapping(m, m)); t1 <- st(b1 <- new$inla.lattice2node.mapping(m, m))
  stopifnot(identical(b0, b1))
  out <- rbind(out, data.frame(what = "inla.lattice2node.mapping", n = m * m, old = t0, new = t1, check = "identical"))
}
out$speedup <- round(out$old / out$new, 1)
print(out, row.names = FALSE)
