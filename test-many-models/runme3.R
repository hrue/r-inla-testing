inla.setOption(INLAjoint.features=TRUE)

nm <- 5
n <- 99
y <- rnorm(n)

off <- matrix(rnorm(n*nm), n, nm)
theta <- matrix(runif(nm, min = -0.2, max = 0.2), 1, nm)

inla.setOption(num.threads = "1:1")

r <- rep(list(list()), nm)
tref.1a <- Sys.time()
for(i in 1:nm) {
    r[[i]]<- inla(y ~ 1,
              data = list(y = y, offset = off[, i]), 
              offset = offset, 
              family = "normal",
              verbose = F)
}
tref.1a <- Sys.time() - tref.1a

wd <- "many.models"
r.tmp <- inla(y ~ 1,
              data = list(y = y, offset = off[, i]), 
              offset = off, 
              family = "normal",
              inla.call = "",
              working.directory = wd, 
              keep = TRUE,
              verbose = FALSE,
              safe = FALSE)

tref.1b <- Sys.time()
rr <- INLA:::inla.run.many(nm, wd, cleanup = TRUE, verbose = !TRUE)
tref.1b <- Sys.time() - tref.1b

print(tref.1a + tref.1b)
print(tref.1a)
print(tref.1b)

a <- c()
b <- c()
for(i in 1:nm) {
    a <- c(a, r[[i]]$mlik[1, 1])
    b <- c(b, rr[[i]]$mlik[1, 1])
}
names(a) <- NULL
names(b) <- NULL
print(a-b)
