source("load_repo.R")
e <- load_repo()
set.seed(1)
args <- commandArgs(TRUE)
nf <- if (length(args)) as.integer(args[1]) else 1
n <- 1000
d <- data.frame(y = rnorm(n), x = rnorm(n))
for (j in 1:nf) d[[paste0("i", j)]] <- sample(1:50, n, TRUE)
fml <- as.formula(paste("y ~ x +", paste0("f(i", 1:nf, ", model = 'iid')", collapse = " + ")))
invisible(e$inla(fml, data = d, inla.call = ""))
CNT <- new.env()
.GlobalEnv$CNT <- CNT
fns <- c("inla.getOption", "inla.os", "inla.os.type", "ctrl_object", "ctrl_update", "ctrl_check", "ctrl_default", "inla.set.hyper", "inla.model.properties",
         "inla.models", "inla.trim.family", "inla.version", "inla.eval", "inla.tempfile", "inla.write.fmesher.file", "inla.set.f.default", "inla.is.model")
for (fn in fns) {
  CNT[[fn]] <- 0L
  suppressMessages(trace(fn, tracer = substitute(CNT[[FN]] <- CNT[[FN]] + 1L, list(FN = fn)), print = FALSE, where = e))
}
for (bf in c("system", "attach", "detach", "sessionInfo", "Sys.time")) {
  CNT[[bf]] <- 0L
  suppressMessages(trace(bf, tracer = substitute(CNT[[FN]] <- CNT[[FN]] + 1L, list(FN = bf)), print = FALSE, where = baseenv()))
}
t0 <- proc.time()
invisible(e$inla(fml, data = d, inla.call = ""))
print(proc.time() - t0)
print(unlist(as.list(CNT))[order(names(as.list(CNT)))])
