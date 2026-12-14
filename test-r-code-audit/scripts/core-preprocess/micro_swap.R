set.seed(1)
n <- 1e6
rf <- data.frame(y = rnorm(n), matrix(sample(1:1000, n * 10, TRUE), n, 10))
rf <- model.frame(~ ., rf)
t <- system.time(for (k in 1:20) { tmp <- rf[, 2]; rf[, 2] <- rf[, 3]; rf[, 3] <- tmp })
cat("per swap (ms):", 1000 * t[["elapsed"]] / 20, "\n")
