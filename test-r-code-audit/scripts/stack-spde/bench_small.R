source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/stack-spde/setup.R")
e2 <- new.env(parent = asNamespace("INLA")); e2$e <- e
sys.source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/stack-spde/new_stack.R", envir = e2)
mesh <- make_mesh(2000)
set.seed(1); loc <- matrix(runif(200), 100, 2); A <- fm_basis(mesh, loc = loc)
idx <- e$inla.spde.make.index("s", mesh$n)
one <- function() e$inla.stack(data = list(y = rnorm(100)), A = list(A, 1),
                               effects = list(idx, list(x = rnorm(100))), tag = "t")
one_raw <- function() e$inla.stack(data = list(y = rnorm(100)), A = list(A, 1),
                                   effects = list(idx, list(x = rnorm(100))), tag = "t", compress = FALSE, remove.unused = FALSE)
s <- one_raw()
cat(sprintf("small stack (100 obs, 2000-node mesh): total %.2f ms, of which compress+remove.unused old %.2f ms new %.2f ms\n",
            1000 * tm(for (i in 1:50) one(), 3) / 50,
            1000 * tm(for (i in 1:50) e$inla.stack.compress(s), 3) / 50,
            1000 * tm(for (i in 1:50) e2$inla.stack.compress(s), 3) / 50))
Rprof("prof_small.out", interval = 0.001); for (i in 1:200) one_raw(); Rprof(NULL)
print(head(summaryRprof("prof_small.out")$by.total, 25))
