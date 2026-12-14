## ----- Configuration ----------------------------------------------------------
suppressPackageStartupMessages(library(INLA))
Sys.setenv(R_HOME = R.home())
bin <- inla.binary.path()
args <- commandArgs(trailingOnly = TRUE)
case <- args[1]
variant <- args[2]
threads <- if (length(args) > 2) args[3] else "1:1"
wd <- getwd()
src <- file.path(wd, case)
source("v02_wrappers.R")
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/rgeneric-cgeneric-callbacks/wrapper_B_full.R")
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/rgeneric-cgeneric-callbacks/wrapper_BC_full.R")

dst <- file.path(wd, "runs", paste(case, variant, gsub(":", "_", threads), sep = "-"))
unlink(dst, recursive = TRUE)
dir.create(dst, recursive = TRUE)
file.copy(file.path(src, "inla.model"), dst, recursive = TRUE)
mf <- file.path(dst, "inla.model", "Model.ini")
ini <- gsub(src, dst, readLines(mf), fixed = TRUE)
writeLines(ini, mf)
rfile <- trimws(sub("^.*\\$inladatadir/", "", grep("rgeneric.file", ini, value = TRUE)))
rpath <- file.path(dst, "inla.model", "data.files", rfile)
tmp <- new.env()
load(rpath, envir = tmp)
logf <- file.path(dst, "calls.txt")
inner <- switch(variant,
  orig = function(cmd, model, theta = NULL) INLA::inla.rgeneric.wrapper(cmd, model, theta),
  memo1 = make_memo(1L),
  memo2 = make_memo(2L),
  memo4 = make_memo(4L),
  B = inla.rgeneric.wrapper.B,
  BC = inla.rgeneric.wrapper.BC
)
## timing and logging proxy: one line per callback
w <- local({
  inner <- inner
  logf <- logf
  function(cmd, model, theta = NULL) {
    t0 <- proc.time()[[3]]
    res <- inner(cmd, model, theta)
    dt <- proc.time()[[3]] - t0
    cat(cmd, sprintf("%.6f", dt), format(theta, digits = 17), "\n", file = logf, append = TRUE)
    res
  }
})
assign("inla.rgeneric.wrapper", w, envir = tmp)
save(list = ls(tmp, all.names = TRUE), envir = tmp, file = rpath)
owd <- setwd(file.path(dst, "inla.model"))
unlink(Sys.glob("results.files-*"), recursive = TRUE)
t0 <- proc.time()[[3]]
out <- system2(bin, c("-v", paste0("-t", threads), "Model.ini"), stdout = TRUE, stderr = TRUE)
wall <- proc.time()[[3]] - t0
setwd(owd)
l <- trimws(readLines(logf))
cmd <- sub(" .*", "", l)
dt <- as.numeric(sapply(strsplit(l, " "), `[`, 2))
th <- sub("^\\S+ \\S+ ?", "", l)
q <- th[cmd == "Q"]
## simulate memo hit rates on the observed (orig) Q theta sequence
sim_hits <- function(seq, k) {
  mem <- character(0); h <- 0L
  for (s in seq) {
    if (s %in% mem) h <- h + 1L else mem <- head(c(s, mem), k)
  }
  h
}
cat(sprintf("[%s %s -t%s] wall %.2f s | %s\n", case, variant, threads, wall,
  trimws(grep("rgeneric-time", out, value = TRUE))))
cat(sprintf("  Q calls %d (%.3f s, %.2f ms/call), distinct %d; lnc %d, lprior %d, initial %.3f s\n",
  length(q), sum(dt[cmd == "Q"]), 1000 * mean(dt[cmd == "Q"]), length(unique(q)),
  sum(cmd == "log.norm.const"), sum(cmd == "log.prior"), sum(dt[cmd == "initial"])))
if (variant == "orig") {
  cat(sprintf("  simulated memo hits: k=1 %d, k=2 %d, k=4 %d, k=8 %d, k=inf %d of %d\n",
    sim_hits(q, 1), sim_hits(q, 2), sim_hits(q, 4), sim_hits(q, 8), length(q) - length(unique(q)), length(q)))
}
cat("  ", grep("Marginal likelihood|^ *Total *:", out, value = TRUE), "\n")
## compare against the orig run with the same thread count
ref <- file.path(wd, "runs", paste(case, "orig", gsub(":", "_", threads), sep = "-"), "inla.model")
if (variant != "orig" && dir.exists(ref)) {
  f0 <- list.files(ref, recursive = TRUE)
  f0 <- grep("^results.files", f0, value = TRUE)
  same <- vapply(f0, function(f) {
    a <- file.path(ref, f); b <- file.path(dst, "inla.model", f)
    file.exists(b) && identical(readBin(a, "raw", file.size(a)), readBin(b, "raw", file.size(b)))
  }, logical(1))
  cat(sprintf("  result files %d, byte-identical %d; differing: %s\n", length(same), sum(same),
    paste(head(basename(dirname(names(same)[!same])), 5), basename(names(same)[!same])[1:min(5, sum(!same))], collapse = ", ")))
}
