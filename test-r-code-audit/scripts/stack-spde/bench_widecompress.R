source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/stack-spde/setup.R")
e2 <- new.env(parent = asNamespace("INLA")); e2$e <- e
sys.source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/stack-spde/new_stack.R", envir = e2)
same <- function(a, b) identical(a$A, b$A) && identical(a$effects, b$effects) && identical(a$data, b$data)
n <- 1e5
set.seed(1)
df <- as.data.frame(matrix(round(rnorm(n * 20), 1), n, 20))
s <- e$inla.stack(data = list(y = rnorm(n)), A = list(1), effects = list(df), compress = FALSE, remove.unused = FALSE)
r1 <- e$inla.stack.compress(s); r2 <- e2$inla.stack.compress(s)
g0 <- gc(reset = TRUE)
cmp("compress n=1e5, 20 covariate columns", function() e$inla.stack.compress(s), function() e2$inla.stack.compress(s), same(r1, r2), reps = 2)
