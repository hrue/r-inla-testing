## Pre-phase scaling with the number of f() terms (installed INLA, with the
## two process-spawn caches patched in-memory so they do not dominate)
suppressMessages(library(INLA)); inla.setOption(num.threads = "2:1")
old_default <- INLA:::inla.getOption.default
assignInNamespace("inla.getOption.default", local({ cache <- NULL; function() { if (is.null(cache)) cache <<- old_default(); cache } }), "INLA")
old_os <- INLA:::inla.os
new_os <- function(type = c("linux", "mac", "mac.arm64", "windows", "else")) { type <- match.arg(type); if (is.null(cache[[type]])) cache[[type]] <<- old_os(type); cache[[type]] }
environment(new_os) <- list2env(list(old_os = old_os, cache = list()), parent = asNamespace("INLA"))
assignInNamespace("inla.os", new_os, "INLA")
set.seed(1); n <- 2000
for (K in c(5, 20, 40)) {
  d <- data.frame(y = rnorm(n))
  for (k in 1:K) d[[paste0("g", k)]] <- sample(30, n, TRUE)
  fo <- as.formula(paste("y ~ 1 +", paste0("f(g", 1:K, ", model = 'iid')", collapse = " + ")))
  Rprof(pf <- tempfile(), interval = 0.002)
  fit <- inla(fo, data = d, control.inla = list(int.strategy = "eb"), control.mode = list(theta = rep(0, K + 1), fixed = TRUE))
  Rprof(NULL)
  s <- summaryRprof(pf)$by.total
  cat(sprintf("K=%d f() terms: Pre %.3f s (%.1f ms/term), Running %.2f, Post %.3f\n", K, fit$cpu.used[["Pre"]], 1000 * fit$cpu.used[["Pre"]] / K, fit$cpu.used[["Running"]], fit$cpu.used[["Post"]]))
  if (K == 40) print(head(s[!grepl("collect", rownames(s)), ], 30))
}
