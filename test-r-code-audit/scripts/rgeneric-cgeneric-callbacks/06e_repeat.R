## Re-run an existing model directory into a fresh copy, n times
source("helpers.R")
Sys.setenv(R_HOME = R.home())
bin <- inla.binary.path()
args <- commandArgs(trailingOnly = TRUE)
src <- file.path(getwd(), args[1])
for (k in seq_len(as.integer(args[2]))) {
  dst <- file.path(getwd(), paste0(args[1], "_rep", k))
  unlink(dst, recursive = TRUE)
  dir.create(dst)
  file.copy(file.path(src, "inla.model"), dst, recursive = TRUE)
  mf <- file.path(dst, "inla.model", "Model.ini")
  writeLines(gsub(src, dst, readLines(mf), fixed = TRUE), mf)
  owd <- setwd(file.path(dst, "inla.model"))
  unlink(Sys.glob("results.files-000000000[1-9]"), recursive = TRUE)
  out <- system2(bin, c("-v", "-t1:1", "Model.ini"), stdout = TRUE, stderr = TRUE)
  setwd(owd)
  cat(basename(dst), ":", grep("rgeneric-time", out, value = TRUE), "\n")
}
