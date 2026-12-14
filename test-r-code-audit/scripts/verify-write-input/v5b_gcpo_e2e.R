## End-to-end context for finding 5: time of inla.group.cv(group.cv=) at n = 1e4
suppressMessages(library(INLA)); inla.setOption(num.threads = "2:1")
set.seed(1); n <- 1e4
d <- data.frame(t = 1:n, g = sample(200, n, TRUE)); d$y <- sin(d$t / 500) + rnorm(200)[d$g] + rnorm(n)
r1 <- inla(y ~ f(t, model = "rw1", scale.model = TRUE) + f(g, model = "iid"), data = d, control.compute = list(control.gcpo = list(enable = TRUE, num.level.sets = 3)))
r2 <- inla(y ~ f(g, model = "iid"), data = d)
cat("fit r2:", r2$cpu.used[["Total"]], "s\n")
t <- system.time(cv <- inla.group.cv(r2, group.cv = inla.group.cv(r1, num.level.sets = 3)))
t2 <- system.time(cv <- inla.group.cv(r2, groups = lapply(r1$gcpo$groups, `[[`, "idx")))
print(t2); print(length(r1$gcpo$groups))
