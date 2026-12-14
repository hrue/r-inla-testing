source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/stack-spde/setup.R")
e2 <- new.env(parent = asNamespace("INLA"))
e2$e <- e
sys.source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/stack-spde/new_stack.R", envir = e2)
mesh <- make_mesh(5000)
cat("mesh nodes:", mesh$n, "\n")
same <- function(a, b) {
  identical(a$A, b$A) && identical(a$effects, b$effects) && identical(a$data, b$data)
}
for (n in c(1e4, 5e4, 2e5)) {
  sts <- make_stacks(mesh, n, compress = FALSE)
  joined <- e$inla.stack(sts$obs, sts$pred, sts$field, compress = FALSE, remove.unused = FALSE)
  for (what in c("obs", "joined")) {
    s <- if (what == "obs") sts$obs else joined
    r_old <- e$inla.stack.compress(s); r_new <- e2$inla.stack.compress(s)
    stopifnot(same(r_old, r_new))
    cmp(sprintf("n=%g %s rows=%d", n, what, s$effects$nrow),
        function() e$inla.stack.compress(s), function() e2$inla.stack.compress(s), same(r_old, r_new))
  }
  ## end-to-end: three sub-stacks compressed + join compressed (default user workflow)
  t_old <- system.time({ st3 <- make_stacks(mesh, n, fun = e$inla.stack); jo <- e$inla.stack(st3$obs, st3$pred, st3$field) })[3]
  fun_new <- function(...) { r <- e$inla.stack(..., compress = FALSE, remove.unused = FALSE); e2$inla.stack.compress(r) }
  t_new <- system.time({ st3n <- make_stacks(mesh, n, fun = function(..., compress) fun_new(...));
                         jn <- e2$inla.stack.compress(e$inla.stack(st3n$obs, st3n$pred, st3n$field, compress = FALSE, remove.unused = FALSE)) })[3]
  cat(sprintf("n=%-6g end-to-end (3 stacks + join, incl. make.A): old %.2fs new %.2fs ratio %.1fx identical=%s\n",
              n, t_old, t_new, t_old / t_new, same(jo, jn)))
}
## Duplicate-heavy case: replicate stack (e.g. space-time with repeated covariates)
n <- 1e5
df <- data.frame(a = rep(1:1000, 100), b = rep(c(0.5, NA), 5e4), f = factor(rep(letters[1:4], 25000)))
s <- e$inla.stack(data = list(y = rnorm(n)), A = list(1), effects = list(df), compress = FALSE, remove.unused = FALSE)
r_old <- e$inla.stack.compress(s); r_new <- e2$inla.stack.compress(s)
cmp(sprintf("dup-heavy n=1e5 kept=%d", r_new$effects$nrow),
    function() e$inla.stack.compress(s), function() e2$inla.stack.compress(s), same(r_old, r_new))
