source("load_repo.R")
e <- load_repo()
library(microbenchmark)
invisible(e$inla.models())
Rprof("f.out", interval = 0.001, event = "elapsed")
for (k in 1:200) e$f(i, model = "iid")
Rprof(NULL)
s <- summaryRprof("f.out")
print(head(s$by.total, 30))
print(summary(microbenchmark(
  f_iid = e$f(i, model = "iid"),
  f_rw2 = e$f(i, model = "rw2"),
  f_ar1 = e$f(i, model = "ar1"),
  getOption = e$inla.getOption("scale.model.default"),
  set.hyper.scopy = e$inla.set.hyper("scopy", "latent"),
  set.hyper.iid = e$inla.set.hyper("iid", "latent"),
  set.hyper.lp = e$inla.set.hyper("lp.scale", "lp.scale"),
  ctrl.group = e$ctrl_update(e$ctrl_object(NULL, "group")),
  ctrl.scopy = e$ctrl_update(e$ctrl_object(NULL, "scopy")),
  times = 30), unit = "ms"))[, c("expr", "min", "median", "mean")]
cat("n hyper scopy:", length(e$inla.models()$latent$scopy$hyper), " lp.scale:", length(e$inla.models()$lp.scale$lp.scale$hyper), "\n")
