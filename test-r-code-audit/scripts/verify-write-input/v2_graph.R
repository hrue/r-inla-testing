## Verify finding 2: graph conversion and writing
suppressMessages({library(INLA); library(Matrix)})
src <- "/Users/haziqj/GitHub/r-inla/.claude/worktrees/r-inla-speed-audit-42a1c5/rinla/R"
e <- new.env(parent = asNamespace("INLA"))
for (f in c("utils.R", "sm.R", "read.graph.R")) sys.source(file.path(src, f), envir = e)
lines <- readLines("/private/tmp/claude-501/s/600391098748/scratchpad/audit/write-input/bench/bench_graph_write.R")
st <- grep("^matrix2graph_new <- function", lines); en <- grep("^for \\(nm in c\\(\"matrix2graph_new\"", lines)
eval(parse(text = lines[st:en]))
for (nm in ls(e)) if (is.function(e[[nm]])) e[[nm]] <- compiler::cmpfun(e[[nm]])
wd <- "/private/tmp/claude-501/s/600391098748/scratchpad/audit/verify-write-input/wd"; dir.create(wd, showWarnings = FALSE)
norm <- function(g) { g$nbs[vapply(g$nbs, is.null, NA)] <- list(numeric()); g }
check <- function(lab, W) {
  f0 <- tempfile(tmpdir = wd); f1 <- tempfile(tmpdir = wd)
  t0 <- system.time({ g0 <- e$inla.read.graph(W); e$inla.write.graph(g0, filename = f0) })[["elapsed"]]
  g1 <- tryCatch(e$matrix2graph_new(if (inherits(W, "nb")) inla.as.sparse(as(spdep::nb2listw(W, style = "B", zero.policy = TRUE), "symmetricMatrix")) else W), error = function(err) err)
  if (inherits(g1, "error")) { cat(lab, "NEW ERROR:", conditionMessage(g1), "\n"); return(invisible()) }
  t1 <- system.time({ g1 <- e$matrix2graph_new(if (inherits(W, "nb")) inla.as.sparse(as(spdep::nb2listw(W, style = "B", zero.policy = TRUE), "symmetricMatrix")) else W); e$write_graph_binary_new(g1, f1) })[["elapsed"]]
  b0 <- readBin(f0, "raw", file.info(f0)$size); b1 <- readBin(f1, "raw", file.info(f1)$size)
  nnull <- sum(vapply(g0$nbs, is.null, NA))
  cat(sprintf("%-34s n=%6d ncc=%5d obj(norm)=%s obj(raw)=%s file=%s nullnbs=%d | cur %.3f new %.3f x%.1f\n", lab, g0$n, g0$cc$n,
              identical(norm(g0), g1), identical(g0, g1), identical(b0, b1), nnull, t0, t1, t0 / t1))
  unlink(c(f0, f1))
}
grid_adj <- function(k, isolate = 0) {
  nr <- k * k; idx <- matrix(1:nr, k, k)
  ii <- c(idx[-k, ], idx[, -k]); jj <- c(idx[-1, ], idx[, -1])
  W <- sparseMatrix(i = c(ii, jj), j = c(jj, ii), x = 1, dims = c(nr, nr))
  if (isolate > 0) { iso <- sample(nr, isolate); W[iso, ] <- 0; W[, iso] <- 0; W <- drop0(W) }
  W
}
set.seed(2)
check("n=1 dense", matrix(1, 1, 1))
check("dense base 6x6 w/ zero row", { m <- matrix(0, 6, 6); m[1,2] <- m[2,1] <- 1; m[3,4] <- m[4,3] <- -2; m })
W <- grid_adj(10); W2 <- W; W2@x[1:5] <- 0  # explicit stored zeros
check("explicit stored zeros", W2)
check("dsC symmetric", forceSymmetric(grid_adj(20)))
A <- grid_adj(15); A[1, 2] <- 0; A <- drop0(A)
check("asymmetric", A)
check("logical lgC", grid_adj(10) > 0)
check("all isolated (diag only)", Diagonal(5))
if (FALSE) {
  nb <- spdep::cell2nb(30, 30); check("spdep nb 30x30", nb)
}
check("grid 56x56 (3136, counties-like)", grid_adj(56))
check("grid 56x56 + 30 islands", grid_adj(56, 30))
check("grid 177x177 (31329, LSOA-like)", grid_adj(177))
check("grid 316x316 + 2000 islands", grid_adj(316, 2000))
