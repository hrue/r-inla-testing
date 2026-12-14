## Hit rate of a K-entry LRU cache of Q results keyed on theta, replayed on the
## callback logs recorded by 16_q_repeat_thetas.R
args <- commandArgs(trailingOnly = TRUE)
for (d in args) {
  l <- trimws(readLines(file.path(d, "calls.txt")))
  cmd <- sub(" .*", "", l)
  q <- sub("^\\S+ ?", "", l)[cmd == "Q"]
  for (K in c(1, 2, 4, 8)) {
    cache <- character(0)
    hits <- 0
    for (t in q) {
      if (t %in% cache) {
        hits <- hits + 1
        cache <- c(t, cache[cache != t])
      } else {
        cache <- head(c(t, cache), K)
      }
    }
    cat(sprintf("%-22s K = %d: %d of %d Q callbacks served from cache (%.0f%%)\n", d, K, hits, length(q), 100 * hits / length(q)))
  }
}
