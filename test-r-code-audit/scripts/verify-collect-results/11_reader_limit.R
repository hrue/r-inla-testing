## Old vs new reader under a vector heap limit (run with R_MAX_VSIZE set)
f <- "/private/tmp/claude-501/s/600391098748/scratchpad/audit/verify-collect-results/fitB/inla.model/results.files-0000000000/predictor/marginal-densities.dat"
old <- function(file) { fp <- file(file, "rb"); len <- file.info(file)$size; xx <- readBin(fp, numeric(), n = len); xx[is.nan(xx)] <- NA; close(fp); xx }
new <- function(file) { len <- file.info(file)$size; fp <- file(file, "rb"); on.exit(close(fp)); xx <- readBin(fp, numeric(), n = len %/% 8); if (anyNA(xx)) xx[is.nan(xx)] <- NA; xx }
cat("limit:", Sys.getenv("R_MAX_VSIZE"), " file MB:", round(file.size(f) / 2^20), "\n")
cat("old:", tryCatch(length(old(f)), error = function(e) conditionMessage(e)), "\n")
cat("new:", tryCatch(length(new(f)), error = function(e) conditionMessage(e)), "\n")
