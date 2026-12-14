## Ablation of helper caches on the 30-f()-term Pre phase (inla.call = "").
source("load_repo.R"); source("patches.R")
route_f <- function(env, fname) {
  fn <- get("inla.interpret.formula", envir = env)
  txt <- gsub("INLA::f(", paste0(fname, "("), deparse(body(fn)), fixed = TRUE)
  body(fn) <- parse(text = paste(txt, collapse = "\n"))[[1]]
  assign("inla.interpret.formula", compiler::cmpfun(fn), envir = env)
  assign(fname, get("f", envir = env), envir = globalenv())
}
variants <- list(none = character(), P1 = "P1", P1_P2 = c("P1", "P2"), P1_P2_P4 = c("P1", "P2", "P4"), P1_P4 = c("P1", "P2", "P3", "P4"))
envs <- lapply(seq_along(variants), function(k) { e <- apply_patches(load_repo(), variants[[k]]); route_f(e, paste0("f_v", k)); e })
names(envs) <- names(variants)
set.seed(1)
n <- 1e4; d <- data.frame(y = rnorm(n), x = rnorm(n))
for (j in 1:30) d[[paste0("i", j)]] <- sample(1:100, n, TRUE)
fml <- as.formula(paste("y ~ x +", paste0("f(i", 1:30, ", model = 'iid')", collapse = " + ")))
for (e in envs) invisible(e$inla(fml, data = d, inla.call = ""))
tm <- sapply(envs, function(e) median(replicate(5, system.time(e$inla(fml, data = d, inla.call = ""))[["elapsed"]])))
names(tm)[5] <- "P1_P2_P3_P4"
print(round(tm, 3))
