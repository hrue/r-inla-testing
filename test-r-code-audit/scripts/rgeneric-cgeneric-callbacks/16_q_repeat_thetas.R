################################################################################
#
# How many Q callbacks repeat a theta that R has already been asked for? A
# logging proxy saved into the rgeneric RData records (cmd, theta) for every
# callback made by the inla binary.
#
################################################################################

## ----- Configuration ----------------------------------------------------------
source("helpers.R")
Sys.setenv(R_HOME = R.home())
bin <- inla.binary.path()
args <- commandArgs(trailingOnly = TRUE)
src <- file.path(getwd(), args[1])
threads <- if (length(args) > 1) args[2] else "1:1"
dst <- file.path(getwd(), paste0(args[1], "_log"))
unlink(dst, recursive = TRUE)
dir.create(dst)
file.copy(file.path(src, "inla.model"), dst, recursive = TRUE)
mf <- file.path(dst, "inla.model", "Model.ini")
ini <- gsub(src, dst, readLines(mf), fixed = TRUE)
writeLines(ini, mf)
rfile <- trimws(sub("^.*\\$inladatadir/", "", grep("rgeneric.file", ini, value = TRUE)))
rpath <- file.path(dst, "inla.model", "data.files", rfile)
tmp <- new.env()
load(rpath, envir = tmp)
logf <- file.path(dst, "calls.txt")
w <- function(cmd, model, theta = NULL) {
  cat(cmd, format(theta, digits = 17), "\n", file = logf, append = TRUE)
  INLA::inla.rgeneric.wrapper(cmd, model, theta)
}
environment(w) <- new.env(parent = globalenv())
environment(w)$logf <- logf
assign("inla.rgeneric.wrapper", w, envir = tmp)
save(list = ls(tmp, all.names = TRUE), envir = tmp, file = rpath)
owd <- setwd(file.path(dst, "inla.model"))
unlink(Sys.glob("results.files-000000000[1-9]"), recursive = TRUE)
out <- system2(bin, c("-v", paste0("-t", threads), "Model.ini"), stdout = TRUE, stderr = TRUE)
setwd(owd)
l <- trimws(readLines(logf))
cmd <- sub(" .*", "", l)
th <- sub("^\\S+ ?", "", l)
q <- th[cmd == "Q"]
lnc <- th[cmd == "log.norm.const"]
cat(sprintf("threads %s: Q callbacks %d, distinct Q thetas %d (%.0f%% repeats); log.norm.const callbacks %d, distinct %d\n",
  threads, length(q), length(unique(q)), 100 * (1 - length(unique(q)) / length(q)), length(lnc), length(unique(lnc))))
