source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/stack-spde/setup.R")
e2 <- new.env(parent = asNamespace("INLA")); e2$e <- e
sys.source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/stack-spde/new_stack.R", envir = e2)
n <- 5000; K <- 100
set.seed(1)
As <- lapply(1:K, function(k) rsparsematrix(n, 200, density = 0.01))
effs <- lapply(1:K, function(k) setNames(list(1:200), paste0("u", k)))
Rprof("prof_mb.out", interval = 0.002)
t1 <- system.time(s <- e$inla.stack(data = list(y = rnorm(n)), A = As, effects = effs, compress = FALSE, remove.unused = FALSE))[3]
Rprof(NULL)
cat("100 blocks, no compress:", t1, "\n")
print(head(summaryRprof("prof_mb.out")$by.total, 10))
r1 <- e$inla.stack.compress(s); r2 <- e2$inla.stack.compress(s)
cmp("compress 100 effect columns (sparse NA layout)", function() e$inla.stack.compress(s), function() e2$inla.stack.compress(s),
    identical(r1$A, r2$A) && identical(r1$effects, r2$effects), reps = 2)
