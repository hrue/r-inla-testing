suppressPackageStartupMessages(library(INLA))
rd <- "/private/tmp/claude-501/s/600391098748/scratchpad/audit/collect-results/run1/inla.model/results.files-0000000000"
xx <- INLA:::inla.read.binary.file(file.path(rd, "predictor/marginal-densities.dat"))
print(length(xx)); print(head(xx, 6))
# check all np equal
np <- xx[2]; L <- 2*np+2
st <- seq(2, length(xx), by = L)
print(table(xx[st])); print(all(xx[st-1] == 0:(length(st)-1)))
q <- INLA:::inla.read.binary.file(file.path(rd, "predictor/quantiles.dat")); print(head(q, 10))
m <- INLA:::inla.read.binary.file(file.path(rd, "predictor/mode.dat")); print(head(m, 10))
s <- INLA:::inla.read.binary.file(file.path(rd, "predictor/summary.dat")); print(head(s, 10))
k <- INLA:::inla.read.binary.file(file.path(rd, "predictor/symmetric-kld.dat")); print(head(k, 10))
x <- INLA:::inla.read.binary.file(file.path(rd, "random.effect0000000001/marginal-densities.dat")); print(table(x[seq(2, length(x), by = 2*x[2]+2)]))
