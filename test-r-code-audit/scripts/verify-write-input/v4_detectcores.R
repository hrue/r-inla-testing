## Verify finding 4: detectCores in inla.getOption.default
suppressMessages(library(INLA)); inla.setOption(num.threads = "2:1")
set.seed(1)
n <- 1000
d <- data.frame(y = rnorm(n), x = rnorm(n))
for (k in 1:10) d[[paste0("g", k)]] <- sample(20, n, TRUE)
fml2 <- y ~ x + f(g1, model = "iid") + f(g2, model = "rw1")
fml10 <- as.formula(paste("y ~ x +", paste0("f(g", 1:10, ", model = 'rw1')", collapse = " + ")))
## count calls
cnt <- 0L
trace(parallel::detectCores, quote(cnt <<- cnt + 1L), print = FALSE, where = asNamespace("INLA"))
invisible(inla(fml2, data = d)); c2 <- cnt; cnt <- 0L
invisible(inla(fml10, data = d)); c10 <- cnt; cnt <- 0L
untrace(parallel::detectCores, where = asNamespace("INLA"))
cat("detectCores calls per inla(): 2 terms", c2, " 10 terms", c10, "\n")
old <- INLA:::inla.getOption.default
new <- function() {
  envir <- inla.get.inlaEnv()
  nt <- envir$.default.num.threads
  if (is.null(nt)) {
    nt <- max(1, min(16, parallel::detectCores(all.tests = TRUE, logical = FALSE)))
    assign(".default.num.threads", nt, envir = envir)
  }
  b <- old; body(b)[[2]] <- quote(nt <- nt); eval(body(b))
}
environment(new) <- asNamespace("INLA")
stopifnot(identical(old(), new()))
tm <- function(f, reps = 7) median(replicate(reps, system.time(inla(f, data = d))[["elapsed"]]))
res <- list()
for (v in c("old", "new", "old", "new")) {
  assignInNamespace("inla.getOption.default", if (v == "old") old else new, "INLA")
  res[[length(res) + 1]] <- c(v, tm(fml2), tm(fml10))
}
print(do.call(rbind, res))
assignInNamespace("inla.getOption.default", new, "INLA")
stopifnot(identical(inla.getOption(), {assignInNamespace("inla.getOption.default", old, "INLA"); inla.getOption()}))
cat("inla.getOption() identical: TRUE\n")
