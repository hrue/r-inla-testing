## ----- Configuration ----------------------------------------------------------
suppressPackageStartupMessages({
  library(INLA)
  library(Matrix)
})
repo <- "/Users/haziqj/GitHub/r-inla/.claude/worktrees/r-inla-speed-audit-42a1c5/rinla/R"
e <- new.env(parent = asNamespace("INLA"))
sys.source(file.path(repo, "rgeneric.R"), envir = e)
old_q <- e$inla.rgeneric.q
new_q <- old_q
src <- deparse(old_q)
k <- grep("Q[Q != 0] <- 1", src, fixed = TRUE)
stopifnot(length(k) == 1)
src[k] <- sub("Q[Q != 0] <- 1", "Q@x[] <- 1", src[k], fixed = TRUE)
new_q <- eval(parse(text = src))
environment(new_q) <- e

for (n in c(1000L, 10000L)) for (opt in c(FALSE, TRUE)) {
  m <- inla.rgeneric.define(inla.rgeneric.ar1.model, n = n, optimize = opt)
  a <- old_q(m, "graph"); b <- new_q(m, "graph")
  qa <- old_q(m, "Q", theta = c(0.5, 1)); qb <- new_q(m, "Q", theta = c(0.5, 1))
  tm <- summary(microbenchmark::microbenchmark(old = old_q(m, "graph"), new = new_q(m, "graph"), times = 30), unit = "ms")
  cat(sprintf("n=%d optimize=%s graph identical %s Q identical %s | graph old %.2f ms new %.2f ms\n",
    n, opt, identical(a, b), identical(qa, qb), tm$median[1], tm$median[2]))
}
## graph with NA, explicit zeros, Inf, dense input and dsC input
gmods <- list(
  na_zero = function(cmd, theta = NULL) { if (cmd == "graph") { M <- sparseMatrix(i = c(1, 2, 3, 1, 1), j = c(1, 2, 3, 2, 3), x = c(2, NA, 0, Inf, -1), dims = c(3, 3), repr = "T"); return(M) }; if (cmd == "initial") return(numeric(0)); NULL },
  dense = function(cmd, theta = NULL) { if (cmd == "graph") return(matrix(c(1, 1, 0, 1, 1, 1, 0, 1, 1), 3)); if (cmd == "initial") return(numeric(0)); NULL },
  dsc = function(cmd, theta = NULL) { if (cmd == "graph") return(forceSymmetric(sparseMatrix(i = c(1, 1, 2), j = c(1, 3, 2), x = c(3, 4, 0), dims = c(3, 3)))); if (cmd == "initial") return(numeric(0)); NULL }
)
for (nm in names(gmods)) {
  m <- inla.rgeneric.define(gmods[[nm]])
  a <- tryCatch(old_q(m, "graph"), error = function(err) paste("ERR", conditionMessage(err)))
  b <- tryCatch(new_q(m, "graph"), error = function(err) paste("ERR", conditionMessage(err)))
  cat(nm, "identical:", identical(a, b), "\n")
}
## large n failure
for (n in c(46340L, 46341L)) {
  m <- inla.rgeneric.define(inla.rgeneric.ar1.model, n = n)
  a <- tryCatch({ t0 <- proc.time()[[3]]; r <- old_q(m, "graph"); sprintf("ok %.2f s", proc.time()[[3]] - t0) }, error = function(err) paste("ERR", conditionMessage(err)), warning = function(w) paste("WARN", conditionMessage(w)))
  b <- tryCatch({ t0 <- proc.time()[[3]]; r <- new_q(m, "graph"); sprintf("ok %.2f s", proc.time()[[3]] - t0) }, error = function(err) paste("ERR", conditionMessage(err)))
  cat(sprintf("n=%d old: %s | new: %s\n", n, a, b))
}
