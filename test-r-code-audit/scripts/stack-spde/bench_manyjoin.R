source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/stack-spde/setup.R")
e2 <- new.env(parent = asNamespace("INLA")); e2$e <- e
sys.source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/stack-spde/new_stack.R", envir = e2)
mesh <- make_mesh(2000)
K <- 300; nk <- 500
set.seed(1)
sts <- lapply(seq_len(K), function(k) {
  loc <- matrix(runif(2 * nk), nk, 2)
  e$inla.stack(data = list(y = rnorm(nk)), A = list(fm_basis(mesh, loc = loc), 1),
               effects = list(list(field = seq_len(mesh$n), field.group = rep(k, mesh$n)),
                              list(x = rnorm(nk), time = rep(k, nk))),
               compress = FALSE, remove.unused = FALSE)   # default tag ""
})
Rprof("prof_many.out", interval = 0.002)
t1 <- system.time(j <- do.call(e$inla.stack, c(sts, compress = FALSE, remove.unused = FALSE)))[3]
Rprof(NULL)
cat("join", K, "untagged stacks (no compress):", t1, "s; rows", j$effects$nrow, "\n")
print(head(summaryRprof("prof_many.out")$by.total, 12))
t2 <- system.time(jc <- e$inla.stack.compress(j))[3]
t3 <- system.time(jn <- e2$inla.stack.compress(j))[3]
cat("compress old", t2, "new", t3, "identical", identical(jc$A, jn$A) && identical(jc$effects, jn$effects), "\n")
