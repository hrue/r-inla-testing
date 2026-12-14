## Benchmark: lincomb row names via sapply(gsub) per element vs one vectorised gsub
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/collect-results/common.R")
old <- function(row.names) { row.names <- sapply(row.names, function(x) gsub("^lincomb[.]", "", x)); names(row.names) <- NULL; row.names }
new <- function(row.names) sub("^lincomb[.]", "", row.names)
for (n in c(1e4, 1e5, 1e6)) {
  rn <- paste0("lincomb.lc", formatC(1:n, width = nchar(n), flag = "0"))
  rn[2] <- "mylincomb.lincomb.x"   # only a leading prefix is removed
  stopifnot(identical(old(rn), new(rn)))
  fmt(sprintf("lincomb names n=%d", n), tm(old(rn), 3), tm(new(rn), 3))
}
