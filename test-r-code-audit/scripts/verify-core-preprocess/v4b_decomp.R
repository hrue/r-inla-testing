suppressPackageStartupMessages(library(Matrix))
set.seed(2); n <- 2e4
d <- data.frame(y = 1, x = rnorm(n), g = factor(sample(1:2000, n, TRUE)))
mm <- MatrixModels::model.Matrix(y ~ x + g, model.frame(y ~ x + g, d), sparse = TRUE)
indN <- seq(0L, n - 1L); indD <- as.double(indN)
p <- mm@p; ii <- mm@i; x <- mm@x; nc <- ncol(mm); col0 <- rnorm(n)
st <- function(f) system.time(f())[["elapsed"]]
cat("mm[,i] only:          ", st(function() for (i in 1:nc) as.numeric(mm[, i])), "\n")
cat("slot col only:        ", st(function() for (i in 1:nc) {col <- numeric(n); r <- seq.int(p[i] + 1L, length.out = p[i + 1L] - p[i]); col[ii[r] + 1L] <- x[r]}), "\n")
cat("cbind(int ALTREP,dbl):", st(function() for (i in 1:nc) cbind(indN, col0)), "\n")
cat("cbind(dbl,dbl):       ", st(function() for (i in 1:nc) cbind(indD, col0)), "\n")
fe <- cbind(indD, col0)
cat("NA filter copy:       ", st(function() for (i in 1:nc) fe[!is.na(fe[, 2]), , drop = FALSE]), "\n")
indM <- 0:(n-1)  # materialised non-ALTREP?
indM2 <- indN + 0L
cat("cbind(materialised int,dbl):", st(function() for (i in 1:nc) cbind(indM2, col0)), "\n")
