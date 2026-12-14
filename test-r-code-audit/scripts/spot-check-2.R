suppressMessages(library(INLA))
inla.setOption(num.threads = "2:1")
e <- new.env(parent = asNamespace("INLA"))
src <- "/Users/haziqj/GitHub/r-inla/.claude/worktrees/r-inla-speed-audit-42a1c5/rinla/R"
for (f in c("utils.R", "sm.R", "stack.R", "read.graph.R")) sys.source(file.path(src, f), envir = e)
med <- function(f, k = 3) median(replicate(k, system.time(f())[["elapsed"]]))

## ----- inla.rw dense construction ------------------------------------------
rw_sparse <- function(n, order = 1L) {
  nr <- n - order
  D <- sparseMatrix(i = rep(seq_len(nr), order + 1L),
                    j = rep(seq_len(nr), order + 1L) + rep(0:order, each = nr),
                    x = rep((-1)^(order:0) * choose(order, 0:order), each = nr),
                    dims = c(nr, n))
  e$inla.as.sparse(crossprod(D))
}
stopifnot(identical(e$inla.rw(200, 2), rw_sparse(200, 2)), identical(e$inla.rw(200, 1), rw_sparse(200, 1)))
for (n in c(1000, 3000)) cat(sprintf("inla.rw(%d, 2): old %.3f s, sparse %.4f s\n", n, med(function() e$inla.rw(n, 2)), med(function() rw_sparse(n, 2))))

## ----- Joining many small stacks ---------------------------------------------
mk <- function(k) inla.stack(data = list(y = rnorm(50)), A = list(1), effects = list(data.frame(b0 = 1, x = rnorm(50))), tag = paste0("s", k))
for (m in c(100, 300)) {
  st <- lapply(seq_len(m), mk)
  cat(sprintf("inla.stack of %d stacks (50 rows each): %.2f s\n", m, med(function() do.call(inla.stack, st), 1)))
}
Rprof("join.out", interval = 0.002)
invisible(do.call(inla.stack, lapply(seq_len(300), mk)))
Rprof(NULL)
print(head(summaryRprof("join.out")$by.total[, 1:2], 12))

## ----- ASCII graph writer with n = 1e5 ------------------------------------------
g <- inla.read.graph(Diagonal(1e5))
f <- tempfile()
inla.write.graph(g, filename = f, mode = "ascii")
cat("ascii header:", readLines(f, n = 1), " storage of n:", typeof(g$n), "\n")
g2 <- g; g2$n <- 1e5
inla.write.graph(g2, filename = f, mode = "ascii")
cat("ascii header with double n:", readLines(f, n = 1), "\n")

## ----- Vectorised numDeriv on a non-elementwise function -------------------------
x <- c(a = 1, b = 2)
fn <- function(x) x / sum(x)
old <- vapply(x, function(xi) numDeriv::grad(fn, xi), numeric(1))
new <- numDeriv::grad(fn, x)
cat("elementwise-loop:", old, " vectorised:", new, " names kept:", !is.null(names(new)), "\n")
