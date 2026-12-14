source("load_repo.R")
e <- load_repo()
library(microbenchmark)
invisible(e$inla.models())
d1e6 <- data.frame(matrix(rnorm(5e6), ncol = 5))
print(summary(microbenchmark(
  model.properties = e$inla.model.properties("iid", "latent"),
  model.properties.lik = e$inla.model.properties("gaussian", "likelihood"),
  getOption = e$inla.getOption("num.threads"),
  inla.os.mac = e$inla.os("mac"),
  inla.os.linux = e$inla.os("linux"),
  ctrl_object_nodata = e$ctrl_object(list(), "compute"),
  ctrl_object_bigdata = e$ctrl_object(list(), "compute", d1e6),
  ctrl_update_compute = e$ctrl_update(e$ctrl_object(list(), "compute")),
  ctrl_update_inla = e$ctrl_update(e$ctrl_object(list(), "inla")),
  ctrl_update_lp_scale = e$ctrl_update(e$ctrl_object(list(), "lp_scale")),
  set.hyper.iid = e$inla.set.hyper("iid", "latent"),
  inla.version = e$inla.version("version"),
  inla.models.warm = e$inla.models(),
  times = 30), unit = "ms"))[, c("expr","min","median","mean")]
