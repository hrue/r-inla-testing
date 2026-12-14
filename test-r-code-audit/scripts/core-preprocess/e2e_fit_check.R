## Full inla() fits (binary run) with current vs all proposed patches; the
## results must be identical apart from timing/log fields.
source("load_repo.R"); source("patches.R")
inla.setOption(num.threads = "1:1")
e0 <- load_repo()
e1 <- apply_patches(load_repo())
sys.source("inla_patched.R", envir = e1, keep.source = FALSE)
route_f <- function(env, fname) {
  fn <- get("inla.interpret.formula", envir = env)
  txt <- gsub("INLA::f(", paste0(fname, "("), deparse(body(fn)), fixed = TRUE)
  body(fn) <- parse(text = paste(txt, collapse = "\n"))[[1]]
  assign("inla.interpret.formula", fn, envir = env)
  assign(fname, get("f", envir = env), envir = globalenv())
}
route_f(e0, "e0_f"); route_f(e1, "e1_f")
set.seed(3)
n <- 2000
d <- data.frame(y = rnorm(n), x1 = rnorm(n), x2 = rnorm(n), g = factor(sample(letters[1:6], n, TRUE)),
                id = sample(1:80, n, TRUE), t = sample(1:30, n, TRUE), rep = sample(1:2, n, TRUE),
                ch = sample(c("u", "v", "w"), n, TRUE))
d$x1[sample(n, 30)] <- NA
d$y[sample(n, 50)] <- NA
d$id2 <- d$id
d$t2 <- d$t
fits <- list(
  numeric_only = list(f = y ~ x1 + x2 + f(id, model = "iid")),
  factor_mix = list(f = y ~ x1 + g + f(t, model = "rw2", replicate = rep) + f(ch, model = "iid")),
  values_copy = list(f = y ~ x2 + f(id, model = "iid", values = 1:100) + f(id2, copy = "id") + f(t2, model = "ar1", group = rep))
)
strip <- function(r) { r$cpu.used <- r$logfile <- r$misc$cpu.used <- r$.args <- r$call <- NULL; r$misc$configs <- NULL; r$misc$log.posterior.mode <- NULL; r }
for (nm in names(fits)) {
  r0 <- e0$inla(fits[[nm]]$f, data = d, control.compute = list(dic = TRUE, config = TRUE))
  r1 <- e1$inla(fits[[nm]]$f, data = d, control.compute = list(dic = TRUE, config = TRUE))
  cat(sprintf("%-13s summary.fixed identical=%s summary.random identical=%s mlik identical=%s model.matrix identical=%s all.equal(stripped)=%s\n",
              nm, identical(r0$summary.fixed, r1$summary.fixed), identical(r0$summary.random, r1$summary.random),
              identical(r0$mlik, r1$mlik), identical(r0$model.matrix, r1$model.matrix), isTRUE(all.equal(strip(r0), strip(r1)))))
}
r0 <- strip(e0$inla(fits[[1]]$f, data = d, control.compute = list(dic = TRUE, config = TRUE)))
r1 <- strip(e1$inla(fits[[1]]$f, data = d, control.compute = list(dic = TRUE, config = TRUE)))
print(all.equal(r0, r1))
for (k in names(r0)) if (!identical(r0[[k]], r1[[k]])) cat("differs:", k, "\n")
h0 <- r0$all.hyper$random[[1]]$hyper$theta; h1 <- r1$all.hyper$random[[1]]$hyper$theta
print(names(h0)[8:9]); print(h0[8:9]); print(h1[8:9])
r0b <- strip(e0$inla(fits[[1]]$f, data = d, control.compute = list(dic = TRUE, config = TRUE)))
cat("e0 vs e0 rerun all.hyper all.equal:", isTRUE(all.equal(r0$all.hyper, r0b$all.hyper)), "\n")
print(all.equal(r0$all.hyper, r0b$all.hyper))
ff <- function(h) rapply(h, function(z) paste(deparse(z), collapse = ""), classes = "function", how = "replace")
cat("all.hyper identical after deparsing functions (e0 vs e1):", identical(ff(r0$all.hyper), ff(r1$all.hyper)), "\n")
