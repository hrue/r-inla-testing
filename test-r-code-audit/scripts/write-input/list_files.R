source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/write-input/common.R")
e <- load_repo()
n <- 1e6
set.seed(1)
dat <- data.frame(y = rnorm(n), x1 = rnorm(n), x2 = rnorm(n), x3 = rnorm(n),
                  fac = factor(sample(letters[1:10], n, TRUE)),
                  id = sample(5000, n, TRUE), t = sample(300, n, TRUE))
dat$y[sample(n, n/10)] <- NA
form <- y ~ x1 + x2 + x3 + fac + f(id, model = "iid") + f(t, model = "rw2")
wd <- fresh_wd()
invisible(e$inla(form, data = dat, inla.call = "", working.directory = wd, keep = TRUE,
     control.predictor = list(compute = TRUE),
     control.compute = list(config = TRUE, dic = TRUE, waic = TRUE, cpo = TRUE, return.marginals.predictor = TRUE)))
d <- list.files(wd, recursive = TRUE, full.names = TRUE)
fi <- file.info(d)
fi <- fi[order(-fi$size), c("size"), drop = FALSE]
fi$size <- round(fi$size / 2^20, 2)
print(fi)
ini <- readLines(file.path(wd, "inla.model", "Model.ini"))
cat("Model.ini lines:", length(ini), "\n")
cat(grep("filename|covariates|offset|Cmatrix", ini, value = TRUE), sep = "\n")
unlink(wd, recursive = TRUE)
