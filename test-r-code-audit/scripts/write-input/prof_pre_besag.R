source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/write-input/common.R")
e <- load_repo()
args <- commandArgs(TRUE)
k <- if (length(args)) as.numeric(args[1]) else 100   # k x k lattice
nr <- k * k
## rook-adjacency on a k x k grid
idx <- matrix(1:nr, k, k)
ii <- c(idx[-k, ], idx[, -k]); jj <- c(idx[-1, ], idx[, -1])
W <- sparseMatrix(i = c(ii, jj), j = c(jj, ii), x = 1, dims = c(nr, nr))
n <- 5 * nr
set.seed(1)
dat <- data.frame(y = rnorm(n), region = sample(nr, n, TRUE))
wd <- fresh_wd()
prof_summary(function() e$inla(y ~ f(region, model = "besag", graph = W, scale.model = TRUE), data = dat, inla.call = "",
                               working.directory = wd, keep = TRUE), top = 30)
unlink(wd, recursive = TRUE)
