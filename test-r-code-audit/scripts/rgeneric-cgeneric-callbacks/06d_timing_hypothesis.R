################################################################################
#
# Are tiny result differences caused by the new wrapper or by timing? Patch the
# original model directory with (a) the unchanged repository wrapper plus a
# 1 ms sleep per Q call and (b) proposal B, and compare each to the original.
#
################################################################################

## ----- Configuration ----------------------------------------------------------
source("helpers.R")
Sys.setenv(R_HOME = R.home())
bin <- inla.binary.path()
wd0 <- file.path(getwd(), "e2e_ar1_orig")
e <- new.env(parent = globalenv())
sys.source(file.path(repo, "rgeneric.R"), envir = e)

slow_wrapper <- function(cmd, model, theta = NULL) {
  if (cmd == "Q") Sys.sleep(0.001)
  INLA::inla.rgeneric.wrapper(cmd, model, theta)
}
environment(slow_wrapper) <- globalenv()

patch_and_run <- function(tag, wrapper) {
  wd1 <- file.path(getwd(), paste0("e2e_ar1_", tag))
  unlink(wd1, recursive = TRUE)
  dir.create(wd1)
  file.copy(file.path(wd0, "inla.model"), wd1, recursive = TRUE)
  mf <- file.path(wd1, "inla.model", "Model.ini")
  ini <- gsub(wd0, wd1, readLines(mf), fixed = TRUE)
  writeLines(ini, mf)
  rfile <- trimws(sub("^.*\\$inladatadir/", "", grep("rgeneric.file", ini, value = TRUE)))
  rpath <- file.path(wd1, "inla.model", "data.files", rfile)
  tmp <- new.env()
  load(rpath, envir = tmp)
  if (!is.null(wrapper)) assign("inla.rgeneric.wrapper", wrapper, envir = tmp)
  save(list = ls(tmp, all.names = TRUE), envir = tmp, file = rpath)
  owd <- setwd(file.path(wd1, "inla.model"))
  unlink(Sys.glob("results.files-000000000[1-9]"), recursive = TRUE)
  out <- system2(bin, c("-v", "-t1:1", "Model.ini"), stdout = TRUE, stderr = TRUE)
  setwd(owd)
  cat(tag, ":", grep("rgeneric-time", out, value = TRUE), "\n")
  wd1
}
source("wrapper_B_full.R")
w_orig2 <- patch_and_run("orig2", NULL)
w_slow <- patch_and_run("slow", slow_wrapper)
w_B2 <- patch_and_run("B2", inla.rgeneric.wrapper.B)
