## Which external processes does one small inla() fit trigger?
suppressMessages(library(INLA)); inla.setOption(num.threads = "2:1")
set.seed(1); n <- 1000
d <- data.frame(y = rnorm(n), x = rnorm(n), id = sample(50, n, TRUE), t = sample(100, n, TRUE))
fo <- y ~ x + f(id, model = "iid") + f(t, model = "rw2")
invisible(inla(fo, data = d))
.log <- new.env(); .log$x <- character()
trace(base::system, quote(assign("x", c(get("x", envir = globalenv()$.log), substr(command, 1, 100)), envir = globalenv()$.log)), print = FALSE)
invisible(inla(fo, data = d))
untrace(base::system)
print(table(.log$x))
