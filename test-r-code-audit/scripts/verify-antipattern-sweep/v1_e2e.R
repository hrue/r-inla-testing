suppressMessages(library(INLA))
inla.setOption(num.threads = "2:1")
ns <- asNamespace("INLA")
old_default <- get("inla.getOption.default", ns)
old_os <- get("inla.os", ns)
new_default <- function() {
  envir <- inla.get.inlaEnv()
  nt <- get0("default.nt", envir = envir, inherits = FALSE)
  if (is.null(nt)) {
    nt <- max(1, min(16, parallel::detectCores(all.tests = TRUE, logical = FALSE)))
    assign("default.nt", nt, envir = envir)
  }
  res <- old_default_body_list
  res$num.threads <- paste0(nt, ":1")
  res
}
## Build the exact old list minus detectCores by evaluating old once
old_default_body_list <- old_default()
environment(new_default) <- list2env(list(old_default_body_list = old_default_body_list), parent = ns)
stopifnot(identical(new_default(), old_default()))
new_os <- function(type = c("linux", "mac", "mac.arm64", "windows", "else")) {
  if (missing(type)) stop("Type of OS is required.")
  type <- match.arg(type)
  envir <- inla.get.inlaEnv()
  key <- paste0("os.is.", type)
  val <- get0(key, envir = envir, inherits = FALSE)
  if (is.null(val)) {
    val <- old_os(type)
    assign(key, val, envir = envir)
  }
  val
}
environment(new_os) <- list2env(list(old_os = old_os), parent = ns)
for (ty in c("linux", "mac", "mac.arm64", "windows", "else")) stopifnot(identical(new_os(ty), old_os(ty)))

set.seed(1)
n <- 1000
d <- data.frame(y = rnorm(n), x = rnorm(n), id = sample(1:50, n, TRUE), t = sample(1:100, n, TRUE))
d$t[1:100] <- 1:100
fml <- y ~ x + f(id, model = "iid") + f(t, model = "rw2")
r <- inla(fml, data = d)
set_mode <- function(m) {
  unlockBinding("inla.getOption.default", ns); unlockBinding("inla.os", ns)
  assign("inla.getOption.default", if (m %in% c("dc", "both")) new_default else old_default, envir = ns)
  assign("inla.os", if (m %in% c("os", "both")) new_os else old_os, envir = ns)
  lockBinding("inla.getOption.default", ns); lockBinding("inla.os", ns)
}
modes <- c("old", "dc", "both")
res <- list()
for (rep in 1:8) for (m in sample(modes)) {
  set_mode(m)
  t0 <- proc.time()[["elapsed"]]
  r <- inla(fml, data = d)
  el <- proc.time()[["elapsed"]] - t0
  res[[length(res) + 1]] <- data.frame(mode = m, wall = el, pre = r$cpu.used[["Pre"]], run = r$cpu.used[["Running"]])
}
res <- do.call(rbind, res)
print(aggregate(cbind(wall, pre, run) ~ mode, res, median))
## q-function
Q <- Diagonal(10, 2)
for (m in c("old", "both", "old", "both")) { set_mode(m); t0 <- proc.time()[[3]]; for (k in 1:5) inla.qinv(Q); cat(m, "qinv per call", (proc.time()[[3]] - t0) / 5, "\n") }
