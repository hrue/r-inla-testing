## Which part of the vectorised parse dominates, and does perl = TRUE help?
source("helpers.R")
x <- rep(c("\tidx = 12345 i = 12345 j = 12346", "\tidx = 12345 Q = -1.59726402"), 1e5)
a <- gsub("[ ]+", " ", gsub("\t", "", x))
b <- gsub(" +", " ", gsub("\t", "", x, fixed = TRUE), perl = TRUE)
cat("identical:", identical(a, b), identical(strsplit(a, "[ ]+"), strsplit(a, " ", fixed = TRUE)), "\n")
tm <- mb(
  gsub_default = gsub("[ ]+", " ", gsub("\t", "", x)),
  gsub_fixed_perl = gsub(" +", " ", gsub("\t", "", x, fixed = TRUE), perl = TRUE),
  strsplit_regex = strsplit(a, "[ ]+"),
  strsplit_fixed = strsplit(a, " ", fixed = TRUE),
  times = 5
)
tm$median <- round(tm$median / 1e3, 1)
print(tm[, c("expr", "median")])
