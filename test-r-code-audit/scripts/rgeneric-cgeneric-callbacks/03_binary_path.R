source("helpers.R")
e <- new.env(parent = asNamespace("INLA"))
sys.source(file.path(repo, "inla.call.R"), envir = e)
print(inla.getOption("inla.call"))
print(e$inla.binary.path(check = TRUE))
print(mb(
  binary_path_check = e$inla.binary.path(check = TRUE),
  binary_path_nocheck = e$inla.binary.path(check = FALSE),
  call_no_remote = e$inla.call.no.remote(),
  version = inla.version("version"),
  bases = INLA:::inla.binary.bases(),
  times = 200
))
Rprof(tf <- tempfile(), interval = 0.001)
for (k in 1:300) e$inla.binary.path(check = TRUE)
Rprof(NULL)
print(head(summaryRprof(tf)$by.total, 15))
