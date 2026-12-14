## Benchmark: Model.ini section writing --- one cat(..., append = TRUE) per
## key (file opened and closed each time) versus buffering a section in memory
## and writing it once.
lines <- sprintf("key%03d = %d\n", 1:300, 1:300)  # ~ number of cat() calls per typical inla() fit
f1 <- tempfile(); f2 <- tempfile(); f3 <- tempfile()
t1 <- median(replicate(20, { file.create(f1); system.time(for (l in lines) cat(l, file = f1, append = TRUE))[["elapsed"]] }))
t2 <- median(replicate(20, { file.create(f2); system.time({ con <- file(f2, "a"); for (l in lines) cat(l, file = con); close(con) })[["elapsed"]] }))
t3 <- median(replicate(20, { file.create(f3); system.time({ buf <- character(length(lines)); for (i in seq_along(lines)) buf[i] <- lines[i]; cat(buf, sep = "", file = f3, append = TRUE) })[["elapsed"]] }))
stopifnot(identical(readLines(f1), readLines(f2)), identical(readLines(f1), readLines(f3)))
cat(sprintf("300 keys: cat(append=TRUE) per key %.1f ms (%.0f us/call) | one connection %.1f ms | buffer + one write %.2f ms\n",
            1000 * t1, 1e6 * t1 / 300, 1000 * t2, 1000 * t3))
