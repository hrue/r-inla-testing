################################################################################
#
# Finding marginal-list-construction: old interpret.vector.list + colnames loop
# vs the proposed vectorised builder
#
################################################################################

## ----- Configuration ----------------------------------------------------------
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/verify-collect-results/common.R")
e <- load_repo()
old_list <- e$inla.interpret.vector.list
new_list <- compiler::cmpfun(function(xx, debug = FALSE, colnames = NULL) {
  if (is.null(xx)) return(NULL)
  len <- length(xx); np <- as.integer(xx[2L]); np2 <- 2L * np + 2L
  regular <- FALSE
  if (!is.na(np) && np >= 1L && len >= np2 && len %% np2 == 0L) {
    m <- len %/% np2
    regular <- isTRUE(all(xx[seq.int(2L, by = np2, length.out = m)] == np))
  }
  dn <- if (is.null(colnames)) NULL else list(NULL, colnames)
  if (regular) {
    at <- list(dim = c(np, 2L), dimnames = dn)
    base <- c(seq.int(3L, np2, by = 2L), seq.int(4L, np2, by = 2L))
    res <- lapply(seq.int(0L, by = np2, length.out = m),
                  function(off) `attributes<-`(xx[base + off], at))
  } else {
    nps <- integer(len %/% 4L); inds <- integer(len %/% 4L); count <- 0L; ind <- 2L
    while (ind < len) { count <- count + 1L; np <- as.integer(xx[ind])
      inds[count] <- ind + 1L; nps[count] <- np; ind <- ind + 2L * np + 2L }
    res <- .mapply(function(s, k) { ii <- seq.int(s, by = 2L, length.out = k)
      `attributes<-`(xx[c(ii, ii + 1L)], list(dim = c(k, 2L), dimnames = dn)) },
      list(inds[seq_len(count)], nps[seq_len(count)]), NULL)
  }
  res
})
## Old pipeline as written in inla.collect.predictor
old_pipe <- compiler::cmpfun(function(xx, nm) {
  rr <- old_list(xx)
  if (!is.null(rr)) {
    names(rr) <- nm
    for (i in seq_along(rr)) colnames(rr[[i]]) <- c("x", "y")
  }
  rr
})
new_pipe <- compiler::cmpfun(function(xx, nm) {
  rr <- new_list(xx, colnames = c("x", "y"))
  if (!is.null(rr)) names(rr) <- nm
  rr
})
rec <- function(np, idx = 0) { x <- sort(rnorm(np)); c(idx, np, as.vector(rbind(x, dnorm(x)))) }

## ----- Edge cases -------------------------------------------------------------
set.seed(2)
chk <- function(label, xx) {
  a <- tryCatch(old_pipe(xx, NULL), error = function(e) paste("ERR", conditionMessage(e)))
  b <- tryCatch(new_pipe(xx, NULL), error = function(e) paste("ERR", conditionMessage(e)))
  cat(sprintf("%-28s identical=%s\n", label, identical(a, b)))
  if (!identical(a, b)) { str(a[1:min(2, length(a))]); str(b[1:min(2, length(b))]) }
}
chk("regular 43", unlist(lapply(1:50, function(i) rec(43, i - 1))))
chk("mixed 43/75", unlist(lapply(1:50, function(i) rec(sample(c(43, 75), 1), i - 1))))
chk("single", rec(43))
chk("1-point", unlist(lapply(1:5, function(i) rec(1, i))))
chk("zero-point mixed", c(rec(3), c(1, 0), rec(3)))
chk("NA values", { x <- unlist(lapply(1:10, function(i) rec(43))); x[c(5, 100, 300)] <- NA; x })
chk("NA in np slot of record 2", { x <- unlist(lapply(1:3, function(i) rec(43))); x[2 + 88] <- NA; x })
chk("regular stride but np differs", c(rec(43), rec(10), rec(10), rec(10), rec(9)))
chk("empty numeric", numeric(0))
chk("NULL", NULL)
## Storage of dim and attribute order
r1 <- rec(43); a <- old_pipe(r1, NULL)[[1]]; b <- new_pipe(r1, NULL)[[1]]
cat("dim storage:", typeof(dim(a)), typeof(dim(b)), " attr order:", names(attributes(a)), "|", names(attributes(b)), "\n")
cat("identical attrib.as.set=FALSE:", identical(a, b, attrib.as.set = FALSE), "\n")

## ----- Real files -------------------------------------------------------------
read <- e$inla.read.binary.file
for (f in c(file.path(rdB, "random.effect0000000001/marginal-densities.dat"),
            file.path(rdB, "predictor/marginal-densities.dat"))) {
  xx <- read(f)
  m <- length(old_list(xx))
  nm <- paste0("Predictor.", INLA:::inla.num(1:m))
  stopifnot(identical(old_pipe(xx, nm), new_pipe(xx, nm)))
  t1 <- med(old_pipe(xx, nm), 5); t2 <- med(new_pipe(xx, nm), 5)
  cat(sprintf("m=%7d  old %.3f s  new %.3f s  ratio %.2fx  (old %.2f us/marg, new %.2f us/marg)\n",
    m, t1, t2, t1 / t2, 1e6 * t1 / m, 1e6 * t2 / m))
}
## Larger synthetic, 3e5 regular and 1e5 variable
xx <- rep(rec(43), 3e5); xx[seq(1, length(xx), by = 88)] <- seq_len(3e5) - 1
nm <- paste0("Predictor.", INLA:::inla.num(1:3e5))
stopifnot(identical(old_pipe(xx, nm), new_pipe(xx, nm)))
t1 <- med(old_pipe(xx, nm), 3); t2 <- med(new_pipe(xx, nm), 3)
cat(sprintf("m=3e5 regular  old %.3f s  new %.3f s  ratio %.2fx\n", t1, t2, t1 / t2))
xx <- unlist(lapply(1:1e5, function(i) rec(sample(c(43, 75), 1), i - 1)))
nm <- paste0("x", 1:1e5)
stopifnot(identical(old_pipe(xx, nm), new_pipe(xx, nm)))
t1 <- med(old_pipe(xx, nm), 3); t2 <- med(new_pipe(xx, nm), 3)
cat(sprintf("m=1e5 variable old %.3f s  new %.3f s  ratio %.2fx\n", t1, t2, t1 / t2))
## Split of old cost: list build vs colnames loop
xx <- read(file.path(rdB, "predictor/marginal-densities.dat"))
rr <- old_list(xx)
cl <- compiler::cmpfun(function(rr) { for (i in seq_along(rr)) colnames(rr[[i]]) <- c("x", "y"); rr })
cat(sprintf("1e5: old interpret %.3f s, colnames loop %.3f s\n", med(old_list(xx), 5), med(cl(rr), 5)))
