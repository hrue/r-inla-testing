source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/stack-spde/setup.R")
e2 <- new.env(parent = asNamespace("INLA")); e2$e <- e
sys.source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/stack-spde/new_stack.R", envir = e2)
same <- function(a, b) identical(a$A, b$A) && identical(a$effects, b$effects) && identical(a$data, b$data)
set.seed(42)
bad <- 0
for (trial in 1:300) {
  n <- sample(2:60, 1)
  df <- data.frame(
    a = sample(c(1:3, NA), n, TRUE),
    b = sample(c(0.5, -0.0, 0, NA_real_), n, TRUE),
    f = factor(sample(c("u", "v", NA), n, TRUE)),
    s = sample(c("x", "y", NA), n, TRUE),
    l = sample(c(TRUE, FALSE, NA), n, TRUE)
  )
  df <- df[, sample(ncol(df), sample(1:5, 1)), drop = FALSE]
  m <- sample(1:4, 1)
  A <- Matrix(rbinom(m * n, 1, 0.3) * sample(c(-1, 1, 2), m * n, TRUE), m, n, sparse = TRUE)
  s <- e$inla.stack(data = list(y = rnorm(m)), A = list(A), effects = list(df), compress = FALSE, remove.unused = FALSE)
  for (ru in c(TRUE, FALSE)) {
    if (!same(e$inla.stack.compress(s, ru), e2$inla.stack.compress(s, ru))) bad <- bad + 1
  }
  if (!same(e$inla.stack.remove.unused(s), e2$inla.stack.remove.unused(s))) bad <- bad + 1
}
cat("random edge-case trials with mismatches:", bad, "of 900\n")
## Known divergence: NA and NaN in the same column tie in order(), so the old
## run detection can merge a NaN row with an NA row.
df <- data.frame(a = c(NA, NaN, NA), b = c(1, 1, 1))
s <- e$inla.stack(data = list(y = 1:2), A = list(Matrix(1, 2, 3, sparse = TRUE)), effects = list(df), compress = FALSE, remove.unused = FALSE)
o <- e$inla.stack.compress(s); nw <- e2$inla.stack.compress(s)
cat("NA/NaN case: old kept rows", o$effects$nrow, "new kept rows", nw$effects$nrow, "\n")
print(o$effects$data); print(nw$effects$data)
cat("NA/NaN case identical:", same(o, nw), "\n"); print(as.matrix(o$A)); print(as.matrix(nw$A))
## Date / POSIXct columns with sub-day / sub-second differences
df <- data.frame(d = as.Date(19000) + c(0, 0.25, 0, 0.25, 1), p = as.POSIXct(1.7e9 + c(0, 0.1, 0, 0.1, 0), origin = "1970-01-01"))
s <- e$inla.stack(data = list(y = 1:2), A = list(Matrix(1, 2, 5, sparse = TRUE)), effects = list(df), compress = FALSE, remove.unused = FALSE)
cat("Date/POSIXct identical:", same(e$inla.stack.compress(s), e2$inla.stack.compress(s)), " kept:", e2$inla.stack.compress(s)$effects$nrow, "\n")
