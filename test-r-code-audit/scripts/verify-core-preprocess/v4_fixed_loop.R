source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/verify-core-preprocess/loader.R")
e <- load_src()
wr <- e$inla.write.fmesher.file
loop_cur <- function(mm, NPredictor, dir) {
  indN <- seq(0L, NPredictor - 1L)
  files <- character(ncol(mm))
  for (i in 1:ncol(mm)) {
    fixed.eff <- cbind(indN, as.numeric(mm[, i]))
    fixed.eff <- fixed.eff[!is.na(fixed.eff[, 2]), , drop = FALSE]
    files[i] <- file.path(dir, sprintf("c%05d", i))
    wr(as.matrix(fixed.eff), filename = files[i])
  }
  files
}
loop_new <- function(mm, NPredictor, dir) {
  indN <- seq(0L, NPredictor - 1L)
  indN.dbl <- as.double(indN)
  mm.is.csc <- is(mm, "CsparseMatrix")
  if (mm.is.csc) { mm.p <- mm@p; mm.i <- mm@i; mm.x <- mm@x }
  files <- character(ncol(mm))
  for (i in 1:ncol(mm)) {
    if (mm.is.csc) {
      col <- numeric(NPredictor)
      rng <- seq.int(mm.p[i] + 1L, length.out = mm.p[i + 1L] - mm.p[i])
      col[mm.i[rng] + 1L] <- mm.x[rng]
    } else col <- as.numeric(mm[, i])
    ok <- !is.na(col)
    fixed.eff <- if (all(ok)) cbind(indN.dbl, col) else cbind(indN.dbl[ok], col[ok])
    files[i] <- file.path(dir, sprintf("c%05d", i))
    wr(fixed.eff, filename = files[i])
  }
  files
}
## R part only (no write)
rpart_cur <- function(mm, NPredictor) { indN <- seq(0L, NPredictor - 1L); for (i in 1:ncol(mm)) { fe <- cbind(indN, as.numeric(mm[, i])); fe <- fe[!is.na(fe[, 2]), , drop = FALSE] }; invisible(NULL) }
rpart_new <- function(mm, NPredictor) { indN.dbl <- as.double(seq(0L, NPredictor - 1L)); p <- mm@p; ii <- mm@i; x <- mm@x
  for (i in 1:ncol(mm)) { col <- numeric(NPredictor); rng <- seq.int(p[i] + 1L, length.out = p[i + 1L] - p[i]); col[ii[rng] + 1L] <- x[rng]; ok <- !is.na(col); fe <- if (all(ok)) cbind(indN.dbl, col) else cbind(indN.dbl[ok], col[ok]) }; invisible(NULL) }

set.seed(2)
designs <- list(
  fac2000_n2e4 = { n <- 2e4; d <- data.frame(y = 1, x = rnorm(n), g = factor(sample(1:2000, n, TRUE))); MatrixModels::model.Matrix(y ~ x + g, model.frame(y ~ x + g, d), sparse = TRUE) },
  fac200_n1e4 = { n <- 1e4; d <- data.frame(y = 1, x = rnorm(n), g = factor(sample(1:200, n, TRUE))); MatrixModels::model.Matrix(y ~ x + g, model.frame(y ~ x + g, d), sparse = TRUE) },
  fac20_n1e4 = { n <- 1e4; d <- data.frame(y = 1, x = rnorm(n), g = factor(sample(1:20, n, TRUE))); MatrixModels::model.Matrix(y ~ x + g, model.frame(y ~ x + g, d), sparse = TRUE) },
  num5_n1e5 = { n <- 1e5; d <- data.frame(y = 1, x1 = rnorm(n), x2 = rnorm(n), x3 = rnorm(n), x4 = rnorm(n), x5 = rnorm(n)); MatrixModels::model.Matrix(y ~ ., model.frame(y ~ ., d), sparse = TRUE) },
  num5_n1e6 = { n <- 1e6; d <- data.frame(y = 1, x1 = rnorm(n), x2 = rnorm(n), x3 = rnorm(n), x4 = rnorm(n), x5 = rnorm(n)); MatrixModels::model.Matrix(y ~ ., model.frame(y ~ ., d), sparse = TRUE) }
)
for (nm in names(designs)) {
  mm <- designs[[nm]]; n <- nrow(mm)
  d1 <- tempfile("a"); d2 <- tempfile("b"); dir.create(d1); dir.create(d2)
  t_cur <- system.time(f1 <- loop_cur(mm, n, d1))[["elapsed"]]
  t_new <- system.time(f2 <- loop_new(mm, n, d2))[["elapsed"]]
  t_cur2 <- system.time(f1 <- loop_cur(mm, n, d1))[["elapsed"]]
  t_new2 <- system.time(f2 <- loop_new(mm, n, d2))[["elapsed"]]
  same <- all(mapply(function(a, b) identical(readBin(a, "raw", file.size(a)), readBin(b, "raw", file.size(b))), f1, f2))
  r_cur <- system.time(rpart_cur(mm, n))[["elapsed"]]; r_new <- system.time(rpart_new(mm, n))[["elapsed"]]
  mb <- sum(file.size(f1)) / 2^20
  cat(sprintf("%-14s class=%s ncol=%d  withwrite cur=%.3f/%.3f new=%.3f/%.3f  Ronly cur=%.3f new=%.3f  bytes-identical=%s  MB written=%.1f\n",
              nm, class(mm)[1], ncol(mm), t_cur, t_cur2, t_new, t_new2, r_cur, r_new, same, mb))
  unlink(c(d1, d2), recursive = TRUE)
}
## Edge cases: column with NA (inla strategy keeps NAs zeroed earlier, but test), all-zero column, explicit zeros, n=1
chk <- function(mm) { n <- nrow(mm); d1 <- tempfile("a"); d2 <- tempfile("b"); dir.create(d1); dir.create(d2)
  f1 <- loop_cur(mm, n, d1); f2 <- loop_new(mm, n, d2)
  all(mapply(function(a, b) identical(readBin(a, "raw", file.size(a)), readBin(b, "raw", file.size(b))), f1, f2)) }
m1 <- Matrix::sparseMatrix(i = c(1, 3, 3), j = c(1, 1, 2), x = c(NA, 0, NaN), dims = c(4, 3))
cat("NA/NaN/explicit-zero/all-zero column:", chk(m1), "\n")
cat("n=1:", chk(Matrix::Matrix(matrix(2.5, 1, 2), sparse = TRUE)), "\n")
mm_dense <- model.matrix(~ x, data.frame(x = c(1, NA, 3)), na.action = na.pass)
cat("dense fallback:", chk(mm_dense), "\n")
