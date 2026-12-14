suppressMessages(library(INLA)); suppressMessages(library(Matrix))
inla.setOption(num.threads = "2:1")
lattice <- function(nr, nc) {
  N <- nr * nc; id <- matrix(1:N, nr, nc)
  i <- c(id[-nr, ], id[, -nc]); j <- c(id[-1, ], id[, -1])
  sparseMatrix(i = c(i, j), j = c(j, i), x = 1, dims = c(N, N))
}
cnt <- new.env(); cnt$rg <- 0; cnt$t <- 0
ns <- asNamespace("INLA")
orig <- ns$inla.read.graph
wrapped <- function(..., size.only = FALSE) { cnt$rg <- cnt$rg + 1; t0 <- proc.time()[[3]]; r <- orig(..., size.only = size.only); cnt$t <- cnt$t + proc.time()[[3]] - t0; r }
unlockBinding("inla.read.graph", ns); assign("inla.read.graph", wrapped, envir = ns); lockBinding("inla.read.graph", ns)
for (side in c(100, 200)) {
  W <- lattice(side, side); N <- nrow(W)
  set.seed(1); d <- data.frame(y = rpois(N, 3), id = 1:N)
  cnt$rg <- 0; cnt$t <- 0
  t0 <- proc.time()[[3]]
  r <- inla(y ~ f(id, model = "besag", graph = W, scale.model = TRUE), family = "poisson", data = d)
  cat(sprintf("besag %dx%d: wall %.2f, read.graph calls %d (%.2f s incl. nested), cpu.used:", side, side, proc.time()[[3]] - t0, cnt$rg, cnt$t)); print(round(r$cpu.used, 2))
}
