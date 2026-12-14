## Verify finding 1: inla.lincomb.section
suppressMessages({library(INLA); library(Matrix)})
src <- "/Users/haziqj/GitHub/r-inla/.claude/worktrees/r-inla-speed-audit-42a1c5/rinla/R"
e <- new.env(parent = asNamespace("INLA"))
for (f in c("utils.R", "sections.R")) sys.source(file.path(src, f), envir = e)
## take the auditor's proposed function verbatim
ab <- new.env()
lines <- readLines("/private/tmp/claude-501/s/600391098748/scratchpad/audit/write-input/bench/bench_lincomb_section.R")
st <- grep("^e\\$inla.lincomb.section.new <- function", lines); en <- grep("^environment\\(e\\$inla.lincomb.section.new\\)", lines)
eval(parse(text = lines[st:(en - 1)]))
environment(e$inla.lincomb.section.new) <- e
for (nm in c("inla.lincomb.section", "inla.lincomb.section.new")) e[[nm]] <- compiler::cmpfun(e[[nm]])
wd <- "/private/tmp/claude-501/s/600391098748/scratchpad/audit/verify-write-input/wd"; dir.create(wd, showWarnings = FALSE)
run_one <- function(fun, lc, contr) {
  dd <- tempfile("lc", tmpdir = wd); dir.create(dd)
  ini <- file.path(dd, "Model.ini"); file.create(ini)
  t <- system.time(err <- tryCatch({fun(file = ini, data.dir = dd, contr = contr, lincomb = lc); NULL}, error = conditionMessage))[["elapsed"]]
  bin <- setdiff(list.files(dd, full.names = TRUE), ini)
  txt <- if (length(bin)) gsub(basename(bin), "BIN", readLines(ini), fixed = TRUE) else readLines(ini)
  raw <- if (length(bin) == 1) readBin(bin, "raw", max(1, file.info(bin)$size)) else NULL
  unlink(dd, recursive = TRUE)
  list(t = t, txt = txt, raw = raw, err = err)
}
cmp <- function(lab, lc, contr = list(verbose = FALSE)) {
  a <- run_one(e$inla.lincomb.section, lc, contr); b <- run_one(e$inla.lincomb.section.new, lc, contr)
  cat(sprintf("%-40s txt=%s raw=%s err=%s | %s\n", lab, identical(a$txt, b$txt), identical(a$raw, b$raw),
              identical(a$err, b$err), if (!is.null(a$err)) a$err else ""))
  if (!identical(a$txt, b$txt)) { cat("  A:", head(a$txt, 12), sep = "|"); cat("\n  B:", head(b$txt, 12), sep = "|"); cat("\n") }
  invisible(list(a = a, b = b))
}
## edge cases
cmp("empty list()", list())
cmp("single unnamed", unname(inla.make.lincombs(t = diag(1))))
lc <- inla.make.lincombs(t = diag(5)); names(lc) <- c("a$b", " sp ", NA, "", "x$$y")
cmp("names with $ / spaces / NA / ''", lc)
cmp("verbose NULL", lc, list()); cmp("verbose TRUE", lc, list(verbose = TRUE))
lc2 <- inla.make.lincombs(t = diag(3)); names(lc2) <- c("a", "b", "a")
cmp("dup name", lc2)
lc3 <- c(inla.make.lincombs(t = diag(2)), list(bad = list(list(t = list(idx = NA, weight = NA)))), inla.make.lincombs(t = diag(2)))
cmp("zero-entry before dup", lc3)
## name "0001" colliding with numbered "lincomb.0001"? width check
lc4 <- inla.make.lincombs(t = diag(12)); names(lc4) <- c("", "01", rep("", 10)); cmp("named '01' vs numbered 01", lc4)
## timing at realistic sizes and large offsets
set.seed(1)
for (nlc in c(500, 2000, 8000)) {
  W <- matrix(runif(nlc * 50), nlc, 50); W[W < 0.8] <- 0
  lc <- inla.make.lincombs(t = W, x1 = rep(1, nlc)); names(lc)[seq(1, nlc, by = 7)] <- ""
  r <- cmp(sprintf("nlc=%d", nlc), lc)
  cat(sprintf("   current %.3f s  proposed %.3f s  x%.1f\n", r$a$t, r$b$t, r$a$t / r$b$t))
}
