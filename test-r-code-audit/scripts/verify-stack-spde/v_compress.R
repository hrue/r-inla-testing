source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/verify-stack-spde/common.R")
e <- src_env(c("stack.R", "spde.common.R"))
e2 <- new.env(parent = e)
## Independent re-implementation of the proposal
e2$row_first <- function(data) {
  n <- nrow(data)
  if (length(data) == 0L) return(NULL)
  key <- NULL
  for (col in data) {
    if (!is.atomic(col) || !is.null(dim(col))) return(NULL)
    if (is.factor(col)) col <- as.integer(col)
    else if (is.object(col)) col <- unclass(col)
    code <- match(col, col)
    if (is.null(key)) key <- code
    else { key <- as.double(key) * (n + 1) + code; key <- match(key, key) }
  }
  key
}
e2$inla.stack.compress <- function(stack, remove.unused = TRUE) {
  if (stack$effects$nrow < 2) return(stack)
  first <- row_first(stack$effects$data)
  if (is.null(first)) return(e$inla.stack.compress(stack, remove.unused))
  keep <- first == seq_along(first)
  ncol.A <- sum(keep)
  index.new <- cumsum(keep)[first]
  for (k in seq_along(stack$effects$index)) {
    stack$effects$index[[k]] <- index.new[stack$effects$index[[k]]]
  }
  A <- inla.as.dgTMatrix(stack$A)
  stack$A <- sparseMatrix(i = A@i + 1L, j = index.new[A@j + 1L], x = A@x,
                          dims = c(nrow(A), ncol.A))
  stack$effects$data <- stack$effects$data[keep, , drop = FALSE]
  stack$effects$nrow <- ncol.A
  if (remove.unused) e$inla.stack.remove.unused(stack) else stack
}
same <- function(a, b) identical(a, b)
for (nm in ls(e2)) environment(e2[[nm]]) <- e2

## ----- Random edge cases ------------------------------------------------------
set.seed(11)
nbad <- 0; ndiff_nan <- 0
for (rep in 1:600) {
  n <- sample(c(1:5, 10, 40), 1)
  pick <- function(type) switch(type,
    dbl = sample(c(0, -0, 1.5, NA, 2), n, TRUE),
    nan = sample(c(NaN, 1, 2), n, TRUE),
    int = sample(c(1L, 2L, NA), n, TRUE),
    chr = sample(c("a", "b", NA, "B"), n, TRUE),
    fac = factor(sample(c("x", "y", NA), n, TRUE), levels = c("y", "x", "z")),
    lgl = sample(c(TRUE, FALSE, NA), n, TRUE),
    date = as.Date("2020-01-01") + sample(c(0, 1, NA), n, TRUE))
  types <- sample(c("dbl", "nan", "int", "chr", "fac", "lgl", "date"), sample(1:4, 1), TRUE)
  df <- as.data.frame(setNames(lapply(types, pick), paste0("v", seq_along(types))))
  A <- Matrix(rbinom(3 * n, 1, 0.5) * runif(3 * n), 3, n, sparse = TRUE)
  s <- tryCatch(e$inla.stack(data = list(y = 1:3), A = list(A), effects = list(df),
                compress = FALSE, remove.unused = FALSE), error = function(err) NULL)
  if (is.null(s)) next
  for (ru in c(TRUE, FALSE)) {
    o <- e$inla.stack.compress(s, ru); nw <- e2$inla.stack.compress(s, ru)
    if (!same(o, nw)) {
      if (any(vapply(df, function(x) is.double(x) && any(is.nan(x)) && any(is.na(x) & !is.nan(x)), NA))) ndiff_nan <- ndiff_nan + 1
      else { nbad <- nbad + 1; if (nbad < 3) { print(df); str(o$effects); str(nw$effects) } }
    }
  }
}
cat("edge mismatches not explained by NA/NaN mix:", nbad, " NA/NaN mix diffs:", ndiff_nan, "\n")

## ----- Realistic SPDE stacks ---------------------------------------------------
set.seed(1)
bnd <- matrix(c(0, 0, 1, 0, 1, 1, 0, 1), 4, 2, byrow = TRUE)
mesh <- fm_mesh_2d(loc.domain = bnd, max.edge = c(0.024, 0.1), offset = c(0.02, 0.1))
cat("mesh nodes", mesh$n, "\n")
build <- function(n, n_pred = 1e4, compress = TRUE) {
  loc <- matrix(runif(2 * n), n, 2)
  A_obs <- inla.spde.make.A(mesh, loc = loc)
  idx <- inla.spde.make.index("s", mesh$n)
  so <- e$inla.stack(data = list(y = rnorm(n)), A = list(A_obs, 1),
    effects = list(c(list(b0 = 1), idx), list(x1 = rnorm(n), x2 = sample(1:5, n, TRUE))),
    tag = "obs", compress = compress, remove.unused = compress)
  lp <- matrix(runif(2 * n_pred), n_pred, 2)
  sp <- e$inla.stack(data = list(y = NA), A = list(inla.spde.make.A(mesh, loc = lp), 1),
    effects = list(c(list(b0 = 1), idx), list(x1 = rnorm(n_pred), x2 = sample(1:5, n_pred, TRUE))),
    tag = "pred", compress = compress, remove.unused = compress)
  list(so = so, sp = sp)
}
for (n in c(1e4, 5e4, 2e5)) {
  b <- build(n, compress = FALSE)
  j <- e$inla.stack(b$so, b$sp, compress = FALSE, remove.unused = FALSE)
  stopifnot(same(e$inla.stack.compress(j), e2$inla.stack.compress(j)))
  to <- mtime(function() e$inla.stack.compress(b$so), 3)
  tn <- mtime(function() e2$inla.stack.compress(b$so), 3)
  tjo <- mtime(function() e$inla.stack.compress(j), 3)
  tjn <- mtime(function() e2$inla.stack.compress(j), 3)
  tA <- mtime(function() inla.spde.make.A(mesh, loc = matrix(runif(2 * n), n, 2)), 3)
  cat(sprintf("n=%g rows(obs)=%d rows(join)=%d | obs old %.0f ms new %.0f ms (%.1fx) | join old %.0f ms new %.0f ms (%.1fx) | make.A %.0f ms\n",
    n, b$so$effects$nrow, j$effects$nrow, 1e3*to, 1e3*tn, to/tn, 1e3*tjo, 1e3*tjn, tjo/tjn, 1e3*tA))
}
## Profile split of old compress at n=2e5
b <- build(2e5, compress = FALSE)
Rprof(tf <- tempfile(), interval = 0.005); for (i in 1:3) e$inla.stack.compress(b$so); Rprof(NULL)
s <- summaryRprof(tf)$by.total; print(head(s[, 1:2], 15))
