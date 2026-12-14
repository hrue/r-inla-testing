INLA:::inla.my.update(b = T)
n <- 10^3
set.seed(123)
y <- rpois(n, lambda = 10)
idx <- sample(1:n, n, replace = TRUE)

for(i in 1:10) {
    tref <- Sys.time()
    r <- inla(y ~ 1 + f(idx, fixed = F), 
              data = data.frame(y, idx),
              family = "poisson",
              inla.call = "/home/hrue/bin/inla.mkl.work", 
              num.threads = "2:1")
    cat("old time: ", Sys.time() - tref, "\n")
}

for(i in 1:10) {
    tref <- Sys.time()
    r <- inla(y ~ 1 + f(idx, fixed = F), 
              data = data.frame(y, idx),
              family = "poisson",
              control.expert = list(opt.loglike = TRUE), 
              working.directory = "/dev/shm/inla", 
              keep = TRUE, 
              inla.call = "/home/hrue/bin/inla-client", 
              num.threads = "2:1")
    cat("new time: ", Sys.time() - tref, "\n")
}
