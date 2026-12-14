################################################################################
#
# gcpo: byte-compiled vs AST-interpreted, both proposed index forms
#
################################################################################

## ----- Configuration ----------------------------------------------------------
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/verify-collect-results/common.R")
set.seed(6)
old_loop <- function(xx, n) {
  offset <- 5 * n
  groups <- rep(list(list()), n)
  for (i in 1:n) {
    nn <- xx[offset + 1]
    if (nn > 0) {
      gg <- xx[offset + 1 + seq_len(nn)]
      cor <- xx[offset + 1 + nn + seq_len(nn)]
    } else {
      gg <- NULL
      cor <- NULL
    }
    groups[[i]] <- list(idx = gg, corr = cor)
    offset <- offset + 1 + 2 * nn
  }
  groups
}
new_loop <- function(xx, n, from = FALSE) {
  nn <- integer(n); start <- integer(n); offset <- 5 * n
  for (i in seq_len(n)) {
    k <- xx[offset + 1]; nn[i] <- k; start[i] <- offset + 2; offset <- offset + 1 + 2 * k
  }
  f <- rep.int(seq_len(n), nn); attr(f, "levels") <- as.character(seq_len(n)); class(f) <- "factor"
  ii <- if (from) sequence(nn, from = start) else rep.int(start - 1L, nn) + sequence(nn)
  gg <- split.default(xx[ii], f); cor <- split.default(xx[ii + rep.int(nn, nn)], f)
  names(gg) <- names(cor) <- NULL
  gg[nn == 0L] <- list(NULL); cor[nn == 0L] <- list(NULL)
  .mapply(list, list(idx = gg, corr = cor), NULL)
}
old_c <- compiler::cmpfun(old_loop); new_c <- compiler::cmpfun(new_loop)
invisible(compiler::enableJIT(0))
for (s in list(c(1e5, 20), c(1e6, 5), c(1e6, 5))) {
  n <- s[1]; nn <- rpois(n, s[2])
  xx <- c(runif(5 * n), unlist(lapply(seq_len(n), function(i) c(nn[i], sample.int(n, nn[i]), runif(nn[i])))))
  stopifnot(identical(old_loop(xx, n), new_loop(xx, n)), identical(old_loop(xx, n), new_loop(xx, n, TRUE)))
  cat(sprintf("n=%g gsize=%g | AST: old %.3f new %.3f new(from) %.3f | compiled: old %.3f new %.3f new(from) %.3f\n",
    n, s[2], med(old_loop(xx, n), 5), med(new_loop(xx, n), 5), med(new_loop(xx, n, TRUE), 5),
    med(old_c(xx, n), 5), med(new_c(xx, n), 5), med(new_c(xx, n, TRUE), 5)))
}
print(class(.Internal(bodyCode(INLA:::inla.collect.gcpo))))
