source("load_repo.R")
e <- load_repo()
set.seed(1)
n <- 1e4
nf <- 30
d <- data.frame(y = rnorm(n), x = rnorm(n))
for (j in 1:nf) d[[paste0("i", j)]] <- sample(1:100, n, TRUE)
fml <- as.formula(paste("y ~ x +", paste0("f(i", 1:nf, ", model = 'iid')", collapse = " + ")))
invisible(e$inla(fml, data = d, inla.call = ""))  # warm
t0 <- proc.time()
for (k in 1:3) invisible(e$inla(fml, data = d, inla.call = ""))
print((proc.time() - t0) / 3)
Rprof("B.out", interval = 0.002, event = "elapsed")
for (k in 1:3) invisible(e$inla(fml, data = d, inla.call = ""))
Rprof(NULL)
s <- summaryRprof("B.out")
print(head(s$by.total, 50))
print(head(s$by.self, 25))
