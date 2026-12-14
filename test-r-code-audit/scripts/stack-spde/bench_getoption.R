suppressMessages(library(INLA))
repo <- "/Users/haziqj/GitHub/r-inla/.claude/worktrees/r-inla-speed-audit-42a1c5/rinla/R"
e <- new.env(parent = asNamespace("INLA"))
sys.source(file.path(repo, "options.R"), envir = e)
sys.source(file.path(repo, "fmesher-transition.R"), envir = e)
## Proposed: options.R with the detectCores() result cached for the session
src <- readLines(file.path(repo, "options.R"))
line <- grep("nt = max(1, min(16, parallel::detectCores(all.tests = TRUE, logical = FALSE)))", src, fixed = TRUE)
stopifnot(length(line) == 1)
src[line] <- "    nt <- inla.default.num.threads()"
src <- c(src,
  "inla.default.num.threads <- function() {",
  "    envir <- inla.get.inlaEnv()",
  "    nt <- get0(\"default.num.threads\", envir = envir, inherits = FALSE)",
  "    if (is.null(nt)) {",
  "        nt <- max(1, min(16, parallel::detectCores(all.tests = TRUE, logical = FALSE)))",
  "        assign(\"default.num.threads\", nt, envir = envir)",
  "    }",
  "    nt",
  "}")
tf <- tempfile(fileext = ".R"); writeLines(src, tf)
e2 <- new.env(parent = asNamespace("INLA"))
sys.source(tf, envir = e2)
sys.source(file.path(repo, "fmesher-transition.R"), envir = e2)
ok <- identical(e$inla.getOption(), e2$inla.getOption()) &&
      identical(e$inla.getOption("num.threads"), e2$inla.getOption("num.threads"))
invisible(capture.output(e$fmesher_deprecate("soft", 2L, "23.08.18", "inla.mesh.fem()", "fmesher::fm_fem()"), type = "message"))
tm <- function(f, k) 1000 * system.time(for (i in seq_len(k)) f())[3] / k
cat(sprintf("inla.getOption('keep'): old %.3f ms new %.3f ms identical=%s\n",
            tm(function() e$inla.getOption("keep"), 200), tm(function() e2$inla.getOption("keep"), 200), ok))
cat(sprintf("fmesher_deprecate (every deprecated inla.mesh.*/inla.spde wrapper): old %.3f ms new %.3f ms\n",
            tm(function() e$fmesher_deprecate("soft", 2L, "23.08.18", "inla.mesh.fem()", "fmesher::fm_fem()"), 200),
            tm(function() e2$fmesher_deprecate("soft", 2L, "23.08.18", "inla.mesh.fem()", "fmesher::fm_fem()"), 200)))
cat(sprintf("inla.setOption('keep', FALSE) (calls inla.validOptions): old %.3f ms new %.3f ms\n",
            tm(function() e$inla.setOption("keep", FALSE), 100), tm(function() e2$inla.setOption("keep", FALSE), 100)))
