## Is the binary run deterministic with -t1:1? Run the original directory twice.
source("helpers.R")
Sys.setenv(R_HOME = R.home())
bin <- inla.binary.path()
args <- commandArgs(trailingOnly = TRUE)
wd <- file.path(getwd(), args[1], "inla.model")
owd <- getwd()
setwd(wd)
unlink(Sys.glob("results.files-000000000[1-9]"), recursive = TRUE)
for (k in 1:2) invisible(system2(bin, c("-v", "-t1:1", "Model.ini"), stdout = TRUE, stderr = TRUE))
f <- list.files("results.files-0000000001", recursive = TRUE)
f <- f[!grepl("inla_rgeneric_wrapper_|cpu-intern|logfile|totaltime", f)]
same <- vapply(f, function(x) {
  a <- file.path("results.files-0000000001", x)
  b <- file.path("results.files-0000000002", x)
  identical(readBin(a, "raw", file.size(a)), readBin(b, "raw", file.size(b)))
}, logical(1))
cat(sprintf("orig vs orig: compared %d, identical %d\n", length(same), sum(same)))
## Numerical difference in mode/summary between runs
rd <- function(d, x) readBin(file.path(d, x), "double", 1e5)
for (x in grep("summary.dat$", f, value = TRUE)[1:2]) print(rbind(rd("results.files-0000000001", x), rd("results.files-0000000002", x)))
