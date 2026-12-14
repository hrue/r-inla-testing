source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/verify-core-preprocess/loader.R")
e <- load_src()
ep <- load_src()
## ----- My own patches (written independently) -----
p1 <- function() {
  envir <- inla.get.inlaEnv()
  nt <- get0("inla.default.num.threads.cache", envir = envir, inherits = FALSE)
  if (is.null(nt)) {
    nt <- max(1, min(16, parallel::detectCores(all.tests = TRUE, logical = FALSE)))
    assign("inla.default.num.threads.cache", nt, envir = envir)
  }
  b <- body(get("inla.getOption.default", envir = e))
  NULL
}
## Build patched getOption.default by replacing the nt line in the original body
orig <- get("inla.getOption.default", envir = e)
bd <- body(orig)
print(bd[[2]])
bd[[2]] <- quote({
  envir <- inla.get.inlaEnv()
  nt <- get0("inla.default.num.threads.cache", envir = envir, inherits = FALSE)
  if (is.null(nt)) {
    nt <- max(1, min(16, parallel::detectCores(all.tests = TRUE, logical = FALSE)))
    assign("inla.default.num.threads.cache", nt, envir = envir)
  }
})
newf <- orig; body(newf) <- bd; environment(newf) <- ep
assign("inla.getOption.default", compiler::cmpfun(newf), envir = ep)
## P2
os_unc <- get("inla.os", envir = ep)
assign("inla.os.uncached", os_unc, envir = ep)
os_new <- function(type = c("linux", "mac", "mac.arm64", "windows", "else")) {
  if (missing(type)) stop("Type of OS is required.")
  type <- match.arg(type)
  envir <- inla.get.inlaEnv()
  key <- paste0("inla.os.cache.", type)
  val <- get0(key, envir = envir, inherits = FALSE)
  if (is.null(val)) { val <- inla.os.uncached(type); assign(key, val, envir = envir) }
  val
}
environment(os_new) <- ep
assign("inla.os", compiler::cmpfun(os_new), envir = ep)

## identity checks
stopifnot(identical(e$inla.getOption(), ep$inla.getOption()))
stopifnot(identical(e$inla.getOption(), ep$inla.getOption()))
for (t in c("linux", "mac", "mac.arm64", "windows", "else")) {
  stopifnot(identical(e$inla.os(t), ep$inla.os(t))); stopifnot(identical(e$inla.os(t), ep$inla.os(t)))
}
stopifnot(identical(e$inla.os.type(), ep$inla.os.type()))
cat("identity OK\n")
library(microbenchmark)
print(microbenchmark(
  detectCores = parallel::detectCores(all.tests = TRUE, logical = FALSE),
  sw_vers = system("sw_vers -productVersion", intern = TRUE),
  getOpt_cur = e$inla.getOption("num.threads"),
  getOpt_new = ep$inla.getOption("num.threads"),
  os_linux_cur = e$inla.os("linux"),
  os_linux_new = ep$inla.os("linux"),
  times = 30), signif = 3)
saveRDS(list(), "/dev/null")
