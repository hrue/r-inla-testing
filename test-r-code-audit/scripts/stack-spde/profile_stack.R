source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/stack-spde/setup.R")
mesh <- make_mesh(5000)
cat("mesh nodes:", mesh$n, "\n")
for (n in c(1e4, 5e4, 2e5)) {
  t_build <- system.time(sts <- make_stacks(mesh, n))
  t_join <- system.time(st <- e$inla.stack(sts$obs, sts$pred, sts$field))
  t_data <- system.time(d <- e$inla.stack.data(st))
  cat(sprintf("n=%g: build 3 stacks %.2fs, join %.2fs, stack.data %.3fs; A %d x %d, effects nrow %d\n",
              n, t_build[3], t_join[3], t_data[3], nrow(st$A), ncol(st$A), st$effects$nrow))
}
n <- 2e5
sts <- make_stacks(mesh, n)
Rprof("/private/tmp/claude-501/s/600391098748/scratchpad/audit/stack-spde/prof_join.out", interval = 0.005)
st <- e$inla.stack(sts$obs, sts$pred, sts$field)
Rprof(NULL)
s <- summaryRprof("/private/tmp/claude-501/s/600391098748/scratchpad/audit/stack-spde/prof_join.out")
print(head(s$by.total, 25))
print(head(s$by.self, 15))
Rprof("/private/tmp/claude-501/s/600391098748/scratchpad/audit/stack-spde/prof_build.out", interval = 0.005)
sts <- make_stacks(mesh, n)
Rprof(NULL)
s <- summaryRprof("/private/tmp/claude-501/s/600391098748/scratchpad/audit/stack-spde/prof_build.out")
print(head(s$by.total, 30))
print(head(s$by.self, 15))
