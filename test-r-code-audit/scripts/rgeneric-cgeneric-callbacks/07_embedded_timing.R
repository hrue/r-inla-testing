################################################################################
#
# Time every rgeneric callback inside the embedded R of the inla binary. A
# timing proxy is saved into the rgeneric RData file. It forwards to the
# repository wrapper or to proposal B, accumulates elapsed time per command,
# and rewrites a small summary file after each call.
#
################################################################################

## ----- Configuration ----------------------------------------------------------
source("helpers.R")
Sys.setenv(R_HOME = R.home())
bin <- inla.binary.path()
args <- commandArgs(trailingOnly = TRUE)
src <- file.path(getwd(), args[1])
source("wrapper_B_full.R")
source("wrapper_BC_full.R")
variants <- if (length(args) > 1) strsplit(args[2], ",")[[1]] else c("orig", "B")
## memo only: the repository wrapper behind a 2-entry theta -> result memo
memo_only <- local({
  qmemo <- new.env()
  function(cmd, model, theta = NULL) {
    if (!isNamespaceLoaded("INLA")) loadNamespace("INLA")
    if (cmd == "Q") {
      for (m in qmemo[[model]]) if (identical(m$theta, theta)) return(m$result)
    }
    result <- INLA::inla.rgeneric.wrapper(cmd, model, theta)
    if (cmd == "Q") assign(model, c(list(list(theta = theta, result = result)), head(qmemo[[model]], 1L)), envir = qmemo)
    result
  }
})

make_timer <- function(inner, out_file) {
  force(inner)
  force(out_file)
  acc <- new.env()
  function(cmd, model, theta = NULL) {
    t0 <- proc.time()[[3]]
    res <- inner(cmd, model, theta)
    dt <- proc.time()[[3]] - t0
    prev <- acc[[cmd]]
    if (is.null(prev)) prev <- c(0, 0)
    acc[[cmd]] <- prev + c(1, dt)
    s <- vapply(ls(acc), function(k) acc[[k]], numeric(2))
    saveRDS(s, out_file)
    res
  }
}

for (variant in variants) {
  dst <- file.path(getwd(), paste0(args[1], "_time_", variant))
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
  tmp$inla.rgeneric.wrapper <- NULL
  inner <- switch(variant,
    orig = function(cmd, model, theta = NULL) {
      if (!isNamespaceLoaded("INLA")) loadNamespace("INLA")
      INLA::inla.rgeneric.wrapper(cmd, model, theta)
    },
    B = inla.rgeneric.wrapper.B,
    memo = memo_only,
    BC = inla.rgeneric.wrapper.BC
  )
  w <- make_timer(inner, file.path(dst, "timing.rds"))
  environment(w)$inner <- inner
  assign("inla.rgeneric.wrapper", w, envir = tmp)
  save(list = ls(tmp, all.names = TRUE), envir = tmp, file = rpath)
  owd <- setwd(file.path(dst, "inla.model"))
  unlink(Sys.glob("results.files-000000000[1-9]"), recursive = TRUE)
  out <- system2(bin, c("-v", "-t1:1", "Model.ini"), stdout = TRUE, stderr = TRUE)
  setwd(owd)
  s <- readRDS(file.path(dst, "timing.rds"))
  cat(sprintf("\n[%s] %s\n", variant, grep("rgeneric-time", out, value = TRUE)))
  cat(grep("Marginal likelihood", out, value = TRUE), "\n")
  print(round(rbind(calls = s[1, ], total_s = s[2, ], ms_per_call = 1000 * s[2, ] / s[1, ]), 3))
}
