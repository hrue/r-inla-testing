n <- 10^2
y <- rnorm(n)
x <- rnorm(n)

inla.setOption(num.threads = "1:1")

a <- Sys.time()
for(i in 1:10) {
    print(system.time( {r <- inla(y ~ x, data = data.frame(y, x), family = "stdnormal", safe = FALSE)}))
}
a <- Sys.time() -a

inla.setOption(working.directory = "/dev/shm")
inla.setOption(inla.call = "/home/hrue/p/inla/work/local/bin/inla-client")

b <- Sys.time()
for(i in 1:10) {
    print(system.time( {r <- inla(y ~ x, data = data.frame(y, x), family = "stdnormal", safe = FALSE)}))
}
b <- Sys.time() -b

print(c(a, b,  as.numeric(a)/as.numeric(b)))

