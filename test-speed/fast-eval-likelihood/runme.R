N <- 10^4
E <- runif(N) 
S <- runif(N) 
size <- sample(1:10, N, replace = TRUE)
off <- runif(N)
off.arg <- runif(N)

INLA:::inla.my.update(b = T)
inla.setOption(num.threads = "1:1")
cat("\nusing num.threads='1:1' and N=", N, "\n")

for (fam in c("stdgaussian", "gaussian", "poisson", "binomial", "nbinomial")) {

    if (fam %in% c("gaussian", "stdgaussian")) {
        y <- scale(rnorm(N))
    } else {
        y <- rbinom(N, size = size, prob = 0.5)
    }
    r <- vector('list', 2)
    k <- 1
    for (opt in c(FALSE, TRUE)) {
        r[[k]] <- inla(y ~ -1 + offset(off) + 
                           f(idx,  hyper = list(
                                       prec = list(prior = "pc.prec",
                                                   param = c(0.1, 0.01),
                                                   initial = 4,
                                                   fixed = !TRUE))), 
                       offset = off.arg, 
                       E = E,
                       scale = S, 
                       Ntrials = size, 
                       data = data.frame(y, off, off.arg, E, S, size, idx = rep(1:10, each = N/2)), 
                       control.inla = list(int.strategy = "eb",
                                           control.vb = list(enable = FALSE),
                                           compute.initial.values = FALSE), 
                       family = fam, 
                       control.family = list(
                           (if (fam %in% "nbinomial") list(variant = 2, hyper = list(size = list(initial = 5,
                                                                                                fixed = TRUE)))
                           else if (fam %in% "gaussian") list(hyper = list(prec = list(initial =
                                                                                           0, fixed = TRUE)))
                           else list())), 
                       control.predictor = list(link = 1), 
                       verbose = FALSE, safe = FALSE, 
                       control.expert = list(opt.loglike = opt))
        ##r[[k]] <- inla.rerun(r[[k]])
        k <- k+1
    }

    eps <- max(abs(r[[1]]$mlik - r[[2]]$mlik))
    a <- (r[[1]]$logfile[grep("Likelihood computations",r[[1]]$logfile)])
    b <- (r[[2]]$logfile[grep("Likelihood computations",r[[2]]$logfile)])

    time.false <- as.numeric(strsplit(a, " +")[[1]][7])
    time.true <- as.numeric(strsplit(b, " +")[[1]][7])

    cat("family", fam, "time.false", time.false, "time.true", time.true, "speedup",
        time.false / time.true, "(eps=", eps, ")\n")
}
