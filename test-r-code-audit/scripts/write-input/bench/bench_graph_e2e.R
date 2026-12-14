## End-to-end: inla() pre phase (inla.call = "") for f(region, model = "besag",
## graph = <sparse matrix>) with the current graph code vs the vectorised
## matrix2graph / connected components / binary writer from bench_graph_write.R
## patched into the INLA namespace (f() and inla.ffield.section both convert).
src_lines <- readLines("/private/tmp/claude-501/s/600391098748/scratchpad/audit/write-input/bench/bench_graph_write.R")
cut <- grep("^set.seed\\(1\\)", src_lines)
eval(parse(text = src_lines[1:(cut - 1)]))
efull <- load_repo()
args <- commandArgs(TRUE); k <- if (length(args)) as.numeric(args[1]) else 316
set.seed(2)
W <- grid_adj(k, 500)
nr <- nrow(W); n <- 3 * nr
dat <- data.frame(y = rnorm(n), region = sample(nr, n, TRUE))
run <- function() {
  wd <- fresh_wd()
  t <- system.time(efull$inla(y ~ f(region, model = "besag", graph = W, scale.model = TRUE), data = dat,
                              inla.call = "", working.directory = wd, keep = TRUE))[["elapsed"]]
  gfile <- grep("^graph = .*inladatadir", readLines(file.path(wd, "inla.model", "Model.ini")), value = TRUE)
  gpath <- file.path(wd, "inla.model", "data.files", basename(trimws(sub("graph = *", "", gfile))))
  b <- readBin(gpath, "raw", file.info(gpath)$size)
  unlink(wd, recursive = TRUE); list(t = t, b = b)
}
r0 <- run(); r0 <- run()
## ----- patch: matrix input goes through the vectorised converter --------------
ns <- asNamespace("INLA")
old_read <- get("inla.read.graph", ns)
new_read <- function(..., size.only = FALSE) {
  args <- list(...)
  g <- args[[1L]]
  if (length(args) == 1L && (is.matrix(g) || is(g, "Matrix")) && !size.only) return(e$matrix2graph_new(g))
  old_read(..., size.only = size.only)
}
new_write <- function(graph, filename = "graph.dat", mode = c("binary", "ascii"), ...) {
  mode <- match.arg(mode)
  g <- inla.read.graph(graph, ...)
  if (mode == "binary") invisible(e$write_graph_binary_new(g, filename)) else stop("ascii not patched")
}
environment(new_read) <- environment(new_write) <- ns
assignInNamespace("inla.read.graph", new_read, ns = "INLA")
assignInNamespace("inla.write.graph", new_write, ns = "INLA")
r1 <- run(); r1 <- run()
stopifnot(identical(r0$b, r1$b))
cat(sprintf("besag graph n=%d: inla() pre phase current %.2f s, patched %.2f s, x%.1f; graph file byte-identical\n",
            nr, r0$t, r1$t, r0$t / r1$t))
