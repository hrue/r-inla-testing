source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/antipattern-sweep/load_repo.R")
e <- compile_env(load_repo())
inla.setOption(num.threads = "2:1")
lattice_adj <- function(nr, nc) {
  n <- nr * nc; id <- matrix(seq_len(n), nr, nc)
  i <- c(id[-nr, ], id[, -nc]); j <- c(id[-1, ], id[, -1])
  sparseMatrix(i = c(i, j), j = c(j, i), x = 1, dims = c(n, n))
}
G <- lattice_adj(200, 200); n <- nrow(G)
set.seed(1); d <- data.frame(y = rpois(n, 5), id = 1:n)
Rprof(pf <- tempfile(), interval = 0.005)
fit <- e$inla(y ~ f(id, model = "besag", graph = G, scale.model = TRUE), family = "poisson", data = d,
              control.inla = list(int.strategy = "eb"))
Rprof(NULL)
print(fit$cpu.used)
lines <- readLines(pf); pre <- lines[!grepl("inla.collect.results", lines)]; writeLines(pre, pf2 <- tempfile())
s2 <- summaryRprof(pf2); print(head(s2$by.total, 40))
