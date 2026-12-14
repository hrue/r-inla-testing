## Verify findings 3-6: read.graph(matrix), add.graph.cc, write.graph, file readers
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/verify-graph-q-utils/common.R")
old <- load_repo(c("read.graph.R", "graph.matrix.R"))
new <- load_repo(c("read.graph.R", "graph.matrix.R"), extra = file.path(aud, "new_graph.R"))
args <- commandArgs(TRUE)
what <- if (length(args)) args[1] else "identity"

norm_null <- function(g) {
  g$nbs <- lapply(g$nbs, function(x) if (is.null(x)) numeric() else x)
  g
}
same_graph <- function(g0, g1) {
  c(raw_identical = identical(g0, g1),
    identical_after_null_norm = identical(norm_null(g0), norm_null(g1)),
    n_null_old = sum(vapply(g0$nbs, is.null, NA)))
}

if (what == "identity") {
  cases <- list(
    rook55 = rook(55, 55),
    islands = islands(20, 22, 50),
    perc = rook(60, 60, drop = 0.6),
    dense_base = as.matrix(rook(6, 7)),
    dsC = as(rook(10, 10), "symmetricMatrix"),
    upper_only = triu(rook(10, 10)),
    logical = rook(10, 10) > 0,
    with_explicit_zero = {M <- as(rook(8, 8), "TsparseMatrix"); M@x[c(3, 50)] <- 0; M},
    with_NA = {M <- as.matrix(rook(5, 5)); M[1, 2] <- NA; M},
    one_node = matrix(0, 1, 1),
    all_isolated = Diagonal(30)
  )
  for (nm in names(cases)) {
    r0 <- tryCatch(old$inla.read.graph(cases[[nm]]), error = function(e) paste("ERROR", conditionMessage(e)))
    r1 <- tryCatch(new$inla.read.graph(cases[[nm]]), error = function(e) paste("ERROR", conditionMessage(e)))
    if (is.character(r0) || is.character(r1)) {
      cat(sprintf("%-20s old: %s | new: %s\n", nm, substr(paste(r0)[1], 1, 60), substr(paste(r1)[1], 1, 60)))
      next
    }
    s <- same_graph(r0, r1)
    cat(sprintf("%-20s %s\n", nm, paste(names(s), s, sep = "=", collapse = " ")))
    if (nm == "with_NA") {
      cat("   NA case nbs[[1]] old:", deparse(r0$nbs[[1]]), " new:", deparse(r1$nbs[[1]]), "\n")
      cat("   NA case nbs[[2]] old:", deparse(r0$nbs[[2]]), " new:", deparse(r1$nbs[[2]]), "\n")
    }
  }
  ## spdep nb object
  if (requireNamespace("spdep", quietly = TRUE)) {
    nb <- spdep::cell2nb(30, 30)
    s <- tryCatch(same_graph(old$inla.read.graph(nb), new$inla.read.graph(nb)),
                  error = function(e) c(error = conditionMessage(e)))
    cat(sprintf("%-20s %s\n", "spdep nb", paste(names(s), s, sep = "=", collapse = " ")))
  }
  ## file graphs: ascii, binary, zero-based, inline, size.only, comments
  g <- old$inla.read.graph(rook(30, 30, drop = 0.3))
  fb <- tempfile(); fa <- tempfile()
  old$inla.write.graph(g, fb, mode = "binary"); old$inla.write.graph(g, fa, mode = "ascii")
  fb1 <- tempfile(); fa1 <- tempfile()
  new$inla.write.graph(g, fb1, mode = "binary"); new$inla.write.graph(g, fa1, mode = "ascii")
  cat("write binary bytes identical:", identical(readBin(fb, "raw", 1e7), readBin(fb1, "raw", 1e7)), "\n")
  cat("write ascii bytes identical:", identical(readBin(fa, "raw", 1e7), readBin(fa1, "raw", 1e7)), "\n")
  print(same_graph(old$inla.read.graph(fb), new$inla.read.graph(fb)))
  print(same_graph(old$inla.read.graph(fa), new$inla.read.graph(fa)))
  cat("size.only binary:", old$inla.read.graph(fb, size.only = TRUE), new$inla.read.graph(fb, size.only = TRUE), "\n")
  cat("size.only ascii:", old$inla.read.graph(fa, size.only = TRUE), new$inla.read.graph(fa, size.only = TRUE), "\n")
  ## zero-based ascii with comments, CRLF line endings, and trailing blanks
  fz <- tempfile()
  writeLines(c("# a comment", "4", "0 1 1  # node zero", "1 2 0 2", "2 2 1 3", "3 1 2   "), fz)
  print(same_graph(old$inla.read.graph(fz), new$inla.read.graph(fz)))
  fcr <- tempfile()
  writeBin(charToRaw("3\r\n1 1 2\r\n2 2 1 3\r\n3 1 2\r\n"), fcr)
  r0 <- tryCatch(old$inla.read.graph(fcr), error = function(e) conditionMessage(e))
  r1 <- tryCatch(new$inla.read.graph(fcr), error = function(e) conditionMessage(e))
  cat("CRLF file identical:", identical(r0, r1), "\n")
  ## nodes listed out of order, and a node listed twice (later wins in old loop)
  fo <- tempfile()
  writeLines(c("3", "3 1 2", "1 1 2", "2 2 1 3"), fo)
  print(same_graph(old$inla.read.graph(fo), new$inla.read.graph(fo)))
  ## inline definition
  print(same_graph(old$inla.read.graph(c(3, 1, "1 2 2 1 1 3", 0)), new$inla.read.graph(c(3, 1, "1 2 2 1 1 3", 0))))
  ## a node with nnbs = 0 not listed at all (old pads)
  fm <- tempfile()
  writeLines(c("3", "1 1 2", "2 1 1"), fm)
  r0 <- tryCatch(old$inla.read.graph(fm), error = function(e) conditionMessage(e))
  r1 <- tryCatch(new$inla.read.graph(fm), error = function(e) conditionMessage(e))
  cat("missing node record: old:", class(r0), " new:", class(r1), " identical:", identical(r0, r1), "\n")
  ## graph2matrix
  cat("graph2matrix identical:", identical(old$inla.graph2matrix(g), new$inla.graph2matrix(g)), "\n")
  gi <- old$inla.read.graph(islands(3, 5, 4))
  cat("graph2matrix islands identical:", identical(old$inla.graph2matrix(gi), new$inla.graph2matrix(gi)), "\n")
}

if (what == "speed") {
  for (case in c("rook55", "rook100", "rook316", "islands10")) {
    A <- switch(case, rook55 = rook(55, 55), rook100 = rook(100, 100), rook316 = rook(316, 316),
                islands10 = islands(10, 100, 200))
    t0 <- el(g0 <- old$inla.read.graph(A))
    t1 <- el(g1 <- new$inla.read.graph(A))
    g0n <- g0; g0n$cc <- NULL
    tc0 <- el(c0 <- old$inla.add.graph.cc(g0n))
    tc1 <- el(c1 <- new$inla.add.graph.cc(g0n))
    fb <- tempfile(); fa <- tempfile()
    tw0 <- el(old$inla.write.graph(g0, fb))
    tw1 <- el(new$inla.write.graph(g0, fb))
    twm0 <- el(old$inla.write.graph(A, fb))
    twm1 <- el(new$inla.write.graph(A, fb))
    trb0 <- el(old$inla.read.graph(fb))
    trb1 <- el(new$inla.read.graph(fb))
    old$inla.write.graph(g0, fa, mode = "ascii")
    tra0 <- el(old$inla.read.graph(fa))
    tra1 <- el(new$inla.read.graph(fa))
    tg0 <- el(old$inla.graph2matrix(g0))
    tg1 <- el(new$inla.graph2matrix(g0))
    cat(sprintf(paste0("%-10s n=%6d ncc=%d | read(matrix) %.3f->%.3f | cc %.3f->%.3f (id %s) | write(graph) %.3f->%.3f",
                       " | write(matrix) %.3f->%.3f | read(bin) %.3f->%.3f | read(ascii) %.3f->%.3f | g2m %.3f->%.3f\n"),
                case, nrow(A), g0$cc$n, t0, t1, tc0, tc1, identical(c0, c1), tw0, tw1, twm0, twm1,
                trb0, trb1, tra0, tra1, tg0, tg1))
  }
}

if (what == "count") {
  ## how often each graph helper runs inside one bym2 inla() call, and its time
  A <- switch(args[2], rook100 = rook(100, 100), rook55 = rook(55, 55), islands = islands(20, 22, 50))
  n <- nrow(A)
  set.seed(2)
  dat <- data.frame(id = seq_len(n), y = rpois(n, 5))
  ns <- asNamespace("INLA")
  stats <- new.env()
  wrap <- function(nm) {
    f <- get(nm, ns)
    stats[[nm]] <- c(calls = 0, time = 0)
    g <- function(...) {
      t <- system.time(r <- f(...))[["elapsed"]]
      stats[[nm]] <- stats[[nm]] + c(1, t)
      r
    }
    assignInNamespace(nm, g, "INLA")
  }
  for (nm in c("inla.read.graph", "inla.write.graph", "inla.graph2matrix", "inla.scale.model.internal",
               "inla.qinv", "inla.qsample", "inla.bym.constr.internal", "inla.pc.bym.phi")) wrap(nm)
  t <- el(r <- inla(y ~ 1 + f(id, model = "bym2", graph = A), family = "poisson", data = dat,
                    control.inla = list(int.strategy = "eb")))
  cat(sprintf("%s n=%d inla() total %.2f s (Pre %.2f, Running %.2f)\n", args[2], n, t,
              r$cpu.used[["Pre"]], r$cpu.used[["Running"]]))
  for (nm in ls(stats)) cat(sprintf("  %-28s calls %3d  inclusive time %.3f s\n", nm, stats[[nm]][1], stats[[nm]][2]))
}
