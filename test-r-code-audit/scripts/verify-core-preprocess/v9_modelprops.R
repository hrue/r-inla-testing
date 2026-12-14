source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/verify-core-preprocess/loader.R")
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/verify-core-preprocess/patch_lib.R")
e0 <- load_src(); route_f(e0, "f_e0")
set.seed(1)
n <- 1000; dt <- data.frame(y = rnorm(n), x = rnorm(n), g = sample(1:50, n, TRUE))
n <- 1e4; d30 <- data.frame(y = rnorm(n), x = rnorm(n)); for (j in 1:30) d30[[paste0("i", j)]] <- sample(1:100, n, TRUE)
f30 <- as.formula(paste("y ~ x +", paste0("f(i", 1:30, ", model = 'iid')", collapse = " + ")))
cnt <- new.env(); cnt$mp <- 0; cnt$tf <- 0; cnt$mpt <- 0
orig_mp <- e0$inla.model.properties; orig_tf <- e0$inla.trim.family
assign("inla.model.properties", function(...) { cnt$mp <- cnt$mp + 1; t0 <- proc.time()[[3]]; r <- orig_mp(...); cnt$mpt <- cnt$mpt + proc.time()[[3]] - t0; r }, envir = e0)
assign("inla.trim.family", function(...) { cnt$tf <- cnt$tf + 1; orig_tf(...) }, envir = e0)
for (case in list(list(y ~ x + f(g, model = "iid"), dt, "tiny"), list(f30, d30, "f30"))) {
  cnt$mp <- 0; cnt$tf <- 0; cnt$mpt <- 0
  t <- system.time(e0$inla(case[[1]], data = case[[2]], inla.call = ""))[["elapsed"]]
  cat(case[[3]], ": model.properties calls =", cnt$mp, " trim.family calls =", cnt$tf, " time inside model.properties =", round(cnt$mpt, 3), "s of Pre", round(t, 3), "\n")
}
e1 <- load_src()
library(microbenchmark)
print(microbenchmark(gauss = e1$inla.model.properties("gaussian", "likelihood"), iid = e1$inla.model.properties("iid", "latent"),
                     trim_lik = e1$inla.trim.family(names(e1$inla.models()$likelihood)), times = 200), signif = 3)
cat("n likelihood names:", length(e1$inla.models()$likelihood), " latent:", length(e1$inla.models()$latent), "\n")
