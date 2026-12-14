source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/verify-core-preprocess/loader.R")
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/verify-core-preprocess/patch_lib.R")
## auditor's P3 implementation, loaded into a separate env to avoid name clashes
aud <- new.env(); sys.source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/core-preprocess/patches.R", envir = aud)
patch_P3 <- function(e) aud$apply_patches(e, "P3")
mk <- function(ps, tag) { e <- load_src(); for (p in ps) get(paste0("patch_", p))(e); route_f(e, paste0("f_", tag)); e }
variants <- list(cur = character(), P3 = "P3", P4 = "P4", P1P2 = c("P1", "P2"), P1P2P4 = c("P1", "P2", "P4"), P1P2P3P4 = c("P1", "P2", "P4", "P3"))
envs <- Map(mk, variants, names(variants))
## identity of P3 over all pairs
e0 <- envs$cur; e3 <- envs$P3; mm <- e0$inla.models(); bad <- 0
for (s in names(mm)) for (m in c(names(mm[[s]]), "nonexistent", toupper(names(mm[[s]])[1]))) {
  a <- tryCatch(suppressWarnings(e0$inla.model.properties(m, s, stop.on.error = FALSE)), error = function(err) conditionMessage(err))
  b <- tryCatch(suppressWarnings(e3$inla.model.properties(m, s, stop.on.error = FALSE)), error = function(err) conditionMessage(err))
  if (!identical(a, b)) bad <- bad + 1
}
cat("P3 mismatches:", bad, "\n")
set.seed(1)
n <- 1000; dt <- data.frame(y = rnorm(n), x = rnorm(n), g = sample(1:50, n, TRUE))
n <- 1e4; d30 <- data.frame(y = rnorm(n), x = rnorm(n)); for (j in 1:30) d30[[paste0("i", j)]] <- sample(1:100, n, TRUE)
f30 <- as.formula(paste("y ~ x +", paste0("f(i", 1:30, ", model = 'iid')", collapse = " + ")))
for (e in envs) { invisible(e$inla(y ~ x + f(g, model = "iid"), data = dt, inla.call = "")); invisible(e$inla(f30, data = d30, inla.call = "")) }
res <- NULL
for (r in 1:7) for (nm in names(envs)) {
  res <- rbind(res, data.frame(v = nm, s = "tiny", t = system.time(envs[[nm]]$inla(y ~ x + f(g, model = "iid"), data = dt, inla.call = ""))[["elapsed"]]))
  res <- rbind(res, data.frame(v = nm, s = "f30", t = system.time(envs[[nm]]$inla(f30, data = d30, inla.call = ""))[["elapsed"]]))
}
print(round(tapply(res$t, list(res$v, res$s), median), 3))
