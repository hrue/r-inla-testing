suppressMessages({library(INLA); library(Matrix); library(fmesher)})
t1 <- system.time(for (i in 1:5) capture.output(sessionInfo()))[["elapsed"]] / 5
cat(sprintf("sessionInfo() with %d loaded namespaces: %.1f ms per call\n", length(loadedNamespaces()), 1e3 * t1))
t2 <- system.time(for (i in 1:5) INLA::inla.version("version"))[["elapsed"]] / 5
cat(sprintf("inla.version('version'): %.1f ms per call (called 2x per inla())\n", 1e3 * t2))
t3 <- system.time(for (i in 1:5) INLA::inla.version("date"))[["elapsed"]] / 5
cat(sprintf("inla.version('date'): %.1f ms per call\n", 1e3 * t3))
## heavier but common session
pk <- c("sf", "dplyr", "ggplot2", "tidyr", "purrr", "terra", "sp", "data.table", "lme4", "mgcv", "survival", "parallel", "stats4", "splines")
for (p in pk) suppressWarnings(suppressMessages(try(requireNamespace(p, quietly = TRUE), silent = TRUE)))
for (p in intersect(pk, loadedNamespaces())) suppressMessages(try(library(p, character.only = TRUE), silent = TRUE))
t1 <- system.time(for (i in 1:5) capture.output(sessionInfo()))[["elapsed"]] / 5
cat(sprintf("sessionInfo() with %d loaded namespaces (%d attached): %.1f ms per call\n", length(loadedNamespaces()), length(search()), 1e3 * t1))
t1 <- system.time(for (i in 1:5) INLA:::inla.paste(Sys.info()))[["elapsed"]] / 5
cat(sprintf("Sys.info(): %.2f ms\n", 1e3 * t1))
