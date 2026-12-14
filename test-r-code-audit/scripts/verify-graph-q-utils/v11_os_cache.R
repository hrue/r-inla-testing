## Extra: per-inla() cost of uncached detectCores() and sw_vers probes (macOS)
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/verify-graph-q-utils/common.R")
args <- commandArgs(TRUE)
set.seed(1)
d <- data.frame(y = rnorm(100), x = rnorm(100))
invisible(inla(y ~ x, data = d))
if (args[1] == "cached") {
  ns <- asNamespace("INLA")
  def <- get("inla.getOption.default", ns)
  cache_def <- def()
  assignInNamespace("inla.getOption.default", function() cache_def, "INLA")
  os <- get("inla.os", ns)
  cache_os <- list()
  assignInNamespace("inla.os", function(type = c("linux", "mac", "mac.arm64", "windows", "else")) {
    if (missing(type)) stop("Type of OS is required.")
    type <- match.arg(type)
    if (is.null(cache_os[[type]])) cache_os[[type]] <<- os(type)
    cache_os[[type]]
  }, "INLA")
}
t <- replicate(8, el(inla(y ~ x, data = d)))
cat(sprintf("%s: trivial inla() median %.3f s (min %.3f)\n", args[1], median(t), min(t)))
