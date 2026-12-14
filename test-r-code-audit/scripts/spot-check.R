suppressMessages(library(INLA))
ns <- asNamespace("INLA")
inla.setOption(num.threads = "2:1")
med <- function(f, k = 7) median(replicate(k, system.time(f())[["elapsed"]]))

## ----- 1. Subprocess spawns per small inla() call ------------------------------
set.seed(1)
d <- data.frame(y = rnorm(1000), x = rnorm(1000), g = sample(1:50, 1000, TRUE))
fit <- function() inla(y ~ x + f(g, model = "iid"), data = d)
invisible(fit())
cnt <- 0L
trace("system", quote(cnt <<- cnt + 1L), print = FALSE, where = baseenv())
invisible(fit())
untrace("system", where = baseenv())
cat("system() calls in one small inla():", cnt, "\n")
cat("detectCores per call (ms):", 1000 * med(function() for (i in 1:20) parallel::detectCores(all.tests = TRUE, logical = FALSE)) / 20, "\n")
cat("inla.os('mac') per call (ms):", 1000 * med(function() for (i in 1:20) INLA:::inla.os("mac")) / 20, "\n")
t_old <- med(fit, 9)
## patch: memoise default options and OS probes for the session
old_default <- ns$inla.getOption.default
old_os <- ns$inla.os
cache <- new.env()
new_default <- function() {
  if (is.null(cache$def)) cache$def <- old_default()
  cache$def
}
new_os <- function(type = c("linux", "mac", "mac.arm64", "windows", "else")) {
  if (missing(type)) stop("Type of OS is required.")
  type <- match.arg(type)
  key <- paste0("os.", type)
  if (is.null(cache[[key]])) cache[[key]] <- old_os(type)
  cache[[key]]
}
environment(new_default) <- environment(new_os) <- list2env(list(cache = cache, old_default = old_default, old_os = old_os), parent = ns)
unlockBinding("inla.getOption.default", ns); assign("inla.getOption.default", new_default, ns)
unlockBinding("inla.os", ns); assign("inla.os", new_os, ns)
stopifnot(identical(INLA:::inla.getOption.default(), old_default()))
invisible(fit())
cnt <- 0L
trace("system", quote(cnt <<- cnt + 1L), print = FALSE, where = baseenv())
r_new <- fit()
untrace("system", where = baseenv())
cat("system() calls after memo:", cnt, "\n")
t_new <- med(fit, 9)
cat(sprintf("small inla() wall: %.3f s -> %.3f s (%.2fx)\n", t_old, t_new, t_old / t_new))
assign("inla.getOption.default", old_default, ns); assign("inla.os", old_os, ns)

## ----- 2. Per-call cost of a q* helper (binary launch) -------------------------
Q <- INLA:::inla.rw(200, order = 2) + Diagonal(200) * 0.01
cat("inla.qsample(n = 1) per call:", med(function() inla.qsample(1, Q), 5), "s\n")
cat("inla.qinv per call:", med(function() inla.qinv(Q), 5), "s\n")

## ----- 3. inla.read.binary.file over-allocation --------------------------------
m <- 1e5; np <- 43L
rec <- function(k) c(k, np, as.vector(rbind(sort(rnorm(np)), runif(np))))
xx <- unlist(lapply(seq_len(m) - 1, rec))
f <- tempfile(); writeBin(xx, f)
new_read <- function(file) {
  len <- file.info(file)$size
  fp <- file(file, "rb"); on.exit(close(fp))
  x <- readBin(fp, numeric(), n = len %/% 8)
  if (anyNA(x)) x[is.nan(x)] <- NA
  x
}
stopifnot(identical(INLA:::inla.read.binary.file(f), new_read(f)))
cat(sprintf("read %.0f MB: old %.3f s, new %.3f s\n", file.info(f)$size / 2^20,
            med(function() INLA:::inla.read.binary.file(f)), med(function() new_read(f))))

## ----- 4. Q[i, i] <- QQ in inla.scale.model.internal ---------------------------
for (k in c(100, 200)) {
  QQ <- INLA:::inla.as.sparse(kronecker(INLA:::inla.rw(k, 1), Diagonal(k)) + kronecker(Diagonal(k), INLA:::inla.rw(k, 1)))
  i <- seq_len(nrow(QQ))
  t_sub <- system.time({Q2 <- QQ; Q2[i, i] <- 2 * QQ[i, i]})[["elapsed"]]
  cat(sprintf("n = %d: Q[i, i] <- QQ takes %.2f s\n", nrow(QQ), t_sub))
}
