## Verify finding 5: gcpo groups writer
lines <- readLines("/private/tmp/claude-501/s/600391098748/scratchpad/audit/write-input/bench/bench_gcpo_groups.R")
st <- grep("^write_cur <- function", lines); en <- grep("^set.seed\\(1\\)", lines)
eval(parse(text = lines[st:(en - 1)]))
write_cur <- compiler::cmpfun(write_cur); write_new <- compiler::cmpfun(write_new)
wd <- "/private/tmp/claude-501/s/600391098748/scratchpad/audit/verify-write-input/wd"; dir.create(wd, showWarnings = FALSE)
cmp <- function(lab, groups) {
  f0 <- tempfile(tmpdir = wd); f1 <- tempfile(tmpdir = wd)
  t0 <- system.time(e0 <- tryCatch({write_cur(list(groups = groups), f0); NULL}, error = conditionMessage, warning = conditionMessage))[["elapsed"]]
  t1 <- system.time(e1 <- tryCatch({write_new(list(groups = groups), f1); NULL}, error = conditionMessage, warning = conditionMessage))[["elapsed"]]
  rd <- function(f) if (file.exists(f)) readBin(f, "raw", max(1, file.info(f)$size)) else NULL
  b0 <- rd(f0); b1 <- rd(f1)
  cat(sprintf("%-38s identical=%s err0=%s err1=%s | cur %.3f new %.3f x%.1f\n", lab, identical(b0, b1),
              if (is.null(e0)) "-" else e0, if (is.null(e1)) "-" else e1, t0, t1, t0 / t1))
  unlink(c(f0, f1))
}
cmp("len 1, self only", list(1))
cmp("len 1, empty", list(integer(0)))
cmp("all empty", list(NULL, integer(0), numeric(0)))
cmp("NA-only group", list(c(NA, NA), 2, c(1, 3)))
cmp("NaN and Inf?", list(c(NaN, 2), c(1, 2)))
cmp("non-integer values", list(c(2.5, 2.7), c(1, 1.2)))
cmp("dup + contains i", list(c(1, 1, 2), c(2, 2, 2), c(3, 1)))
cmp("list(idx,corr) w/ idx NULL", list(list(idx = c(1, 2), corr = c(1, .5)), list(idx = NULL, corr = NULL)))
cmp("list first, vector later", list(list(idx = c(1, 2), corr = c(1, .5)), c(2, 1)))
cmp("names(groups[[1]]) != idx,corr + list", list(list(a = 1, b = 2), list(idx = 2, corr = 1)))
cmp("vector first, list later", list(c(1, 2), list(idx = c(2, 1), corr = c(1, 0.3))))
set.seed(3)
for (n in c(1e4, 1e5)) {
  grp <- lapply(seq_len(n), function(i) { k <- sample(5:30, 1); idx <- unique(c(i, sample(n, k))); list(idx = idx, corr = runif(length(idx))) })
  cmp(sprintf("n=%g list(idx,corr)", n), grp)
  cmp(sprintf("n=%g integer vectors", n), lapply(grp, `[[`, "idx"))
}
