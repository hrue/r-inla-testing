## Verify finding 7: inla.sparse.get per row inside inla.make.lincombs
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/verify-graph-q-utils/common.R")
old <- load_repo(c("sm.R", "lincomb.R"))
new <- load_repo(c("sm.R", "lincomb.R"))
## patched inla.make.lincombs: split the dgTMatrix triplets by row once
body_txt <- deparse(old$inla.make.lincombs)
body_txt <- sub("row <- inla.sparse.get(values[[k]], row = idx)",
                "row <- list(j = rows.j[[k]][[idx]], values = rows.x[[k]][[idx]])",
                body_txt, fixed = TRUE)
body_txt <- sub("name <- paste(\"lc\", inla.num(1:n), sep = \"\")",
                paste("name <- paste(\"lc\", inla.num(1:n), sep = \"\")",
                      "rows.j <- list(); rows.x <- list()",
                      "for (k in seq_along(values)) if (!is.null(values[[k]]) && is(values[[k]], \"dgTMatrix\")) {",
                      "  r <- factor(values[[k]]@i + 1L, levels = seq_len(nrow(values[[k]])))",
                      "  rows.j[[k]] <- split(values[[k]]@j + 1, r); rows.x[[k]] <- split(values[[k]]@x, r) }",
                      sep = "\n"),
                body_txt, fixed = TRUE)
new$inla.make.lincombs <- eval(parse(text = body_txt), envir = new)
environment(new$inla.make.lincombs) <- new

args <- commandArgs(TRUE)
what <- if (length(args)) args[1] else "speed"

if (what == "speed") {
  set.seed(1)
  for (nlc in c(500, 2000, 10000)) {
    M <- sparseMatrix(i = rep(seq_len(nlc), each = 10), j = sample.int(5000, 10 * nlc, TRUE),
                      x = rnorm(10 * nlc), dims = c(nlc, 5000))
    t0 <- el(lc0 <- old$inla.make.lincombs(u = M))
    t1 <- el(lc1 <- new$inla.make.lincombs(u = M))
    cat(sprintf("nlc=%5d make.lincombs old %.3f s new %.3f s ratio %.1f identical %s\n",
                nlc, t0, t1, t0 / t1, identical(lc0, lc1)))
  }
  ## mixed arguments: a sparse matrix with an empty row, a dense matrix and a vector
  M <- sparseMatrix(i = c(1, 1, 3), j = c(2, 4, 1), x = c(1, 2, 3), dims = c(4, 5))
  D <- matrix(c(0, 1, NA, 2, 0, 0, 3, 0), 4, 2)
  lc0 <- old$inla.make.lincombs("(Intercept)" = c(1, 1, NA, 1), u = M, v = D)
  lc1 <- new$inla.make.lincombs("(Intercept)" = c(1, 1, NA, 1), u = M, v = D)
  cat("mixed args identical:", identical(lc0, lc1), "\n")
}

if (what == "e2e") {
  nlc <- as.numeric(args[2])
  set.seed(1)
  m <- 2000
  dat <- data.frame(y = rnorm(m), idx = seq_len(m))
  M <- sparseMatrix(i = rep(seq_len(nlc), each = 10), j = sample.int(m, 10 * nlc, TRUE),
                    x = rnorm(10 * nlc), dims = c(nlc, m))
  t0 <- el(lc0 <- old$inla.make.lincombs(idx = M))
  t1 <- el(lc1 <- new$inla.make.lincombs(idx = M))
  t_fit <- el(r <- inla(y ~ 1 + f(idx, model = "iid"), data = dat, lincomb = lc0,
                        control.inla = list(int.strategy = "eb")))
  cat(sprintf("e2e nlc=%d: make.lincombs old %.2f s new %.3f s; inla() %.2f s (Pre %.2f Running %.2f Post %.2f)\n",
              nlc, t0, t1, t_fit, r$cpu.used[["Pre"]], r$cpu.used[["Running"]], r$cpu.used[["Post"]]))
  e <- new.env(parent = asNamespace("INLA"))
  ff <- tempfile(); dd <- tempfile(); dir.create(dd)
  t_sec <- el(INLA:::inla.lincomb.section(file = ff, data.dir = dd, contr = list(verbose = FALSE), lincomb = lc0))
  cat(sprintf("  inla.lincomb.section alone: %.2f s\n", t_sec))
}
