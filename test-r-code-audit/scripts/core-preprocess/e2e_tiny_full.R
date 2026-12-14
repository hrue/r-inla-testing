## Whole inla() wall time (binary included) for a small model, current vs
## patched; also counts system() subprocess spawns per call.
source("load_repo.R"); source("patches.R"); inla.setOption(num.threads = "1:1")
e0 <- load_repo()
e1 <- apply_patches(load_repo())
sys.source("inla_patched.R", envir = e1, keep.source = FALSE)
for (nm in c("inla", "inla.core", "inla.core.safe")) assign(nm, compiler::cmpfun(get(nm, envir = e1)), envir = e1)
route_f <- function(env, fname) {
  fn <- get("inla.interpret.formula", envir = env)
  txt <- gsub("INLA::f(", paste0(fname, "("), deparse(body(fn)), fixed = TRUE)
  body(fn) <- parse(text = paste(txt, collapse = "\n"))[[1]]
  assign("inla.interpret.formula", compiler::cmpfun(fn), envir = env)
  assign(fname, get("f", envir = env), envir = globalenv())
}
route_f(e0, "e0_f"); route_f(e1, "e1_f")
set.seed(1)
n <- 1000
d <- data.frame(y = rnorm(n), x = rnorm(n), i = sample(1:50, n, TRUE), t = sample(1:30, n, TRUE))
fml <- y ~ x + f(i, model = "iid") + f(t, model = "rw1")
invisible(capture.output(e0$inla(fml, data = d), e1$inla(fml, data = d)))
CNT <- new.env(); CNT$n <- 0L
suppressMessages(trace("system", tracer = quote(CNT$n <- CNT$n + 1L), print = FALSE, where = baseenv()))
CNT$n <- 0L; invisible(capture.output(r0 <- e0$inla(fml, data = d))); n0 <- CNT$n
CNT$n <- 0L; invisible(capture.output(r1 <- e1$inla(fml, data = d))); n1 <- CNT$n
untrace("system", where = baseenv())
t0 <- t1 <- numeric(5); p0 <- p1 <- numeric(5)
for (k in 1:5) {
  invisible(capture.output(t0[k] <- system.time(r0 <- e0$inla(fml, data = d))[["elapsed"]])); p0[k] <- r0$cpu.used[["Pre"]]
  invisible(capture.output(t1[k] <- system.time(r1 <- e1$inla(fml, data = d))[["elapsed"]])); p1[k] <- r1$cpu.used[["Pre"]]
}
cat(sprintf("system() spawns per inla(): cur=%d new=%d\n", n0, n1))
cat(sprintf("whole inla(): cur=%.3fs new=%.3fs (%.2fx) | Pre: cur=%.3fs new=%.3fs (%.2fx)\n",
            median(t0), median(t1), median(t0)/median(t1), median(p0), median(p1), median(p0)/median(p1)))
cat("summary.fixed identical:", identical(r0$summary.fixed, r1$summary.fixed), "\n")
