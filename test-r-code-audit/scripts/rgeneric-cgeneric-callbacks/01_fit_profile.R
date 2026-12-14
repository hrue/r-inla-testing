################################################################################
#
# Measure how much of an rgeneric inla() fit is spent in the R callback, and
# count callbacks per command (debug = TRUE writes one stderr line per call).
#
################################################################################

## ----- Configuration ----------------------------------------------------------
suppressPackageStartupMessages(library(INLA))
inla.setOption(num.threads = "2:1")
args <- commandArgs(trailingOnly = TRUE)
n <- if (length(args)) as.integer(args[1]) else 1000L
opt <- if (length(args) > 1) as.logical(args[2]) else FALSE
dbg <- if (length(args) > 2) as.logical(args[3]) else FALSE

set.seed(1)
rho <- 0.9
x <- as.numeric(arima.sim(list(ar = rho), n = n) * sqrt(1 - rho^2))
y <- x + rnorm(n, sd = 0.3)

model_fun <- if (opt) inla.rgeneric.ar1.model.opt else inla.rgeneric.ar1.model
model <- inla.rgeneric.define(model_fun, n = n, debug = dbg, optimize = opt)
wd <- file.path(getwd(), sprintf("wd_%d_%s", n, opt))
unlink(wd, recursive = TRUE)
t0 <- Sys.time()
r <- inla(
  y ~ -1 + f(idx, model = model),
  data = data.frame(y = y, idx = seq_len(n)),
  verbose = TRUE, keep = TRUE, working.directory = wd,
  control.inla = list(int.strategy = "auto")
)
el <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
cat(sprintf("n=%d opt=%s elapsed=%.2f s  cpu.used: %s\n", n, opt, el,
  paste(names(r$cpu.used), round(r$cpu.used, 3), collapse = " ")))
log <- r$logfile
cat(grep("rgeneric-time|fn-calls|Stage|Total|Running|Pre |Post ", log, value = TRUE), sep = "\n")
if (dbg) {
  ent <- grep("Rgeneric: Enter with cmd=", log, value = TRUE)
  cmd <- sub(".*cmd= ([^ ,]+).*", "\\1", ent)
  print(table(cmd))
}
