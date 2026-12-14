source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/stack-spde/setup.R")
## env with the proposed vectorised regex helper
e3 <- new.env(parent = asNamespace("INLA"))
sys.source(file.path(repo, "spde.common.R"), envir = e3)
sys.source(file.path(repo, "spde2.R"), envir = e3)
e3$inla.regex.match <- function(x, match) vapply(strsplit(x, match), function(s) s[1L], "") == ""
## methods call the (now vectorised) matcher once instead of via sapply()
e3$inla.extract.el.matrix <- function(M, match, by.row = TRUE, ...) {
  if (by.row) M[inla.regex.match(rownames(M), match), , drop = FALSE]
  else M[, inla.regex.match(colnames(M), match), drop = FALSE]
}
environment(e3$inla.extract.el.matrix) <- e3
e3$inla.extract.el.data.frame <- e3$inla.extract.el.matrix
e3$inla.extract.el.list <- function(M, match, ...) M[inla.regex.match(names(M), match)]
environment(e3$inla.extract.el.list) <- e3
mesh <- make_mesh(1000)
sp <- e$inla.spde2.matern(mesh, B.tau = cbind(0, 1, 0, mesh$loc[, 1]), B.kappa = cbind(0, 0, 1, 0))
blc <- rownames(sp$param.inla$BLC)
cat("mesh nodes", mesh$n, "BLC rows", length(blc), "\n")
xg <- seq(-3, 3, length.out = 75)
marg <- cbind(x = xg, y = dnorm(xg))
hyp <- data.frame(mean = 1:3, row.names = c("Theta1 for field", "Theta2 for field", "Theta3 for field"))
fake <- list(
  summary.random = list(field = data.frame(ID = 1:mesh$n)),
  summary.hyperpar = hyp,
  marginals.hyperpar = setNames(rep(list(marg), 3), rownames(hyp)),
  summary.spde2.blc = list(field = data.frame(mean = rnorm(length(blc)), sd = 1)),
  marginals.spde2.blc = list(field = rep(list(marg), length(blc)))
)
class(fake) <- "inla"
ro <- e$inla.spde2.result(fake, "field", sp, do.transform = FALSE)
rn <- e3$inla.spde2.result(fake, "field", sp, do.transform = FALSE)
cmp(sprintf("spde2.result do.transform=FALSE (BLC %d)", length(blc)),
    function() e$inla.spde2.result(fake, "field", sp, do.transform = FALSE),
    function() e3$inla.spde2.result(fake, "field", sp, do.transform = FALSE), identical(ro, rn), reps = 1)
if (FALSE) t_tr <- system.time(rt <- e3$inla.spde2.result(fake, "field", sp, do.transform = TRUE))[3]
if (FALSE) cat(sprintf("spde2.result do.transform=TRUE (new regex): %.1f s; size of result %.0f MB\n", t_tr,
            0))
Rprof("prof_res.out", interval = 0.002)
for (i in 1:3) e3$inla.spde2.result(fake, "field", sp, do.transform = FALSE)
Rprof(NULL)
print(head(summaryRprof("prof_res.out")$by.total, 15))
