suppressPackageStartupMessages(library(INLA))
inla.setOption(num.threads = "2:1")
repo <- "/Users/haziqj/GitHub/r-inla/.claude/worktrees/r-inla-speed-audit-42a1c5/rinla/R"
e <- new.env(parent = asNamespace("INLA"))
sys.source(file.path(repo, "cgeneric.R"), envir = e)
shlib <- "/private/tmp/claude-501/s/600391098748/scratchpad/audit/rgeneric-cgeneric-callbacks/cg/cgeneric-demo.so"
cmodel <- e$inla.cgeneric.define(model = "inla_cgeneric_ar1_model", shlib = shlib, n = 5L)
tfile <- file.path(getwd(), "dump5.txt")
cm <- cmodel
cm$f$cgeneric$debug <- FALSE
cm$f$cgeneric$.q <- TRUE
cm$f$cgeneric$.q.file <- tfile
try(inla(y ~ -1 + f(one, model = cm), data = data.frame(y = NA, one = 1), silent = 2L, verbose = FALSE), silent = TRUE)
cat(readLines(tfile), sep = "\n")
