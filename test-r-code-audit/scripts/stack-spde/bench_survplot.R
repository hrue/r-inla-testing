suppressPackageStartupMessages(library(INLA))
e <- new.env(parent = asNamespace("INLA"))
sys.source("/Users/haziqj/GitHub/r-inla/.claude/worktrees/r-inla-speed-audit-42a1c5/rinla/R/surv.R", envir = e)
plot_surv1_new <- function(object, legend = TRUE, ...) {
  time <- object$time; upper <- object$upper; lower <- object$lower
  event <- object$event; truncation <- object$truncation
  nn <- length(time)
  xmax <- max(time, upper, lower, event)
  plot(c(0, xmax + xmax / 8), c(0, nn), type = "n", xlab = "time", ylab = "", axes = FALSE)
  axis(1); axis(2, labels = FALSE, tick = FALSE)
  i <- seq_len(nn)
  x0 <- ifelse(event >= 3, lower, truncation)
  x1 <- c(time, lower, upper, upper, upper)[i + nn * c(1, 0, 2, 3, 4)[event + 1]]
  segments(x0, i, x1, i)
  xs <- c(time, lower, upper, upper, time)[i + nn * c(1, 0, 2, 3, 4)[event + 1]]
  sy <- c(">", "*", "<", "|", "*")[event + 1]
  text(xs, i, sy)
  e3 <- event == 3
  if (any(e3)) text(lower[e3], i[e3], "|")
  invisible()
}
set.seed(1); N <- 5000
ev <- sample(0:4, N, TRUE); t1 <- rexp(N); t2 <- t1 + rexp(N)
s <- inla.surv(t1, ev, time2 = t2)
pdf(NULL)
t_old <- system.time(e$inla.plot.inla.surv.1(s, legend = FALSE))[3]
t_new <- system.time(plot_surv1_new(s, legend = FALSE))[3]
dev.off()
cat(sprintf("plot.inla.surv N=%d: old %.2f s new %.3f s ratio %.0fx\n", N, t_old, t_new, t_old / t_new))
