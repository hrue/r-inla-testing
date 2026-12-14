################################################################################
#
# inla.cgeneric.q(): runs inla() so that the binary writes a text dump of the
# model, then parses it line by line. Time the whole call, then compare the
# repository parser with a vectorised parser on the same dump.
#
################################################################################

## ----- Configuration ----------------------------------------------------------
source("helpers.R")
inla.setOption(num.threads = "2:1")
e <- new.env(parent = asNamespace("INLA"))
sys.source(file.path(repo, "cgeneric.R"), envir = e)
args <- commandArgs(trailingOnly = TRUE)
n <- if (length(args)) as.integer(args[1]) else 10000L
shlib <- normalizePath("cg/cgeneric-demo.so")
cmodel <- e$inla.cgeneric.define(model = "inla_cgeneric_ar1_model", shlib = shlib, n = n)

## ----- Whole call -------------------------------------------------------------
t0 <- proc.time()[[3]]
q0 <- e$inla.cgeneric.q(cmodel)
t_all <- proc.time()[[3]] - t0
cat(sprintf("n = %d: inla.cgeneric.q() total %.2f s\n", n, t_all))

## ----- Produce the dump once, as inla.cgeneric.q() does --------------------------
tfile <- tempfile()
cm <- cmodel
cm$f$cgeneric$debug <- FALSE
cm$f$cgeneric$.q <- TRUE
cm$f$cgeneric$.q.file <- tfile
t0 <- proc.time()[[3]]
try(inla(y ~ -1 + f(one, model = cm), data = data.frame(y = NA, one = 1), silent = 2L, verbose = FALSE), silent = TRUE)
t_inla <- proc.time()[[3]] - t0
res_raw <- readLines(tfile)
cat(sprintf("  inla() part %.2f s, dump has %d lines\n", t_inla, length(res_raw)))

## ----- Repository parser (body of inla.cgeneric.q after readLines) -----------------
parse_cur <- function(res) {
  opt <- options(warn = -1)
  on.exit(options(opt))
  result <- list()
  for (i in seq_along(res)) {
    res[i] <- gsub("\t", "", res[i])
    res[i] <- gsub("[ ]+", " ", res[i])
  }
  split.char <- function(i) strsplit(res[i], "[ ]+")[[1]]
  split <- function(i) as.numeric(split.char(i))
  line <- 1
  stopifnot(split.char(line)[1] == "CGENERIC_BEGIN")
  line <- line + 2
  ntheta <- split(line)[3]
  line <- line + 1
  theta <- numeric(ntheta)
  for (i in seq_len(ntheta)) {
    theta[i] <- split(line)[6]
    line <- line + 1
  }
  line <- line + 1
  result$theta <- theta
  nelm <- split(line)[6]
  line <- line + 1
  ii <- numeric(nelm)
  jj <- numeric(nelm)
  for (i in seq_len(nelm)) {
    ij <- split(line)[c(6, 9)]
    ii[i] <- ij[1]
    jj[i] <- ij[2]
    line <- line + 1
  }
  G <- sparseMatrix(i = ii + 1, j = jj + 1)
  G <- G + t(G)
  diag(G) <- 1
  result$graph <- G
  line <- line + 2
  stopifnot(split.char(line)[1] == "optimized")
  line <- line + 1
  qq <- numeric(nelm)
  for (i in seq_len(nelm)) {
    qq[i] <- split(line)[6]
    line <- line + 1
  }
  Q <- sparseMatrix(i = ii + 1, j = jj + 1, x = qq)
  dQ <- diag(Q)
  Q <- Q + t(Q)
  diag(Q) <- dQ
  result$Q <- Q
  line <- line + 1
  nelm <- split(line)[3]
  line <- line + 1
  mu <- numeric(nelm)
  for (i in seq_len(nelm)) {
    mu[i] <- split(line)[6]
    line <- line + 1
  }
  result$mu <- mu
  line <- line + 1
  result$log.prior <- split(line)[3]
  line <- line + 2
  result$log.norm.const <- split(line)[3]
  line <- line + 1
  stopifnot(split.char(line)[1] == "CGENERIC_END")
  result
}

## ----- Vectorised parser: same line arithmetic, one strsplit per block -------------
parse_new <- function(res) {
  opt <- options(warn = -1)
  on.exit(options(opt))
  res <- gsub(" +", " ", gsub("\t", "", res, fixed = TRUE), perl = TRUE)
  split.char <- function(i) strsplit(res[i], "[ ]+")[[1]]
  split <- function(i) as.numeric(split.char(i))
  ## token k of each line in rows; every line of a block has the same layout
  fields <- function(rows, k) {
    if (!length(rows)) {
      return(matrix(numeric(0), nrow = 0, ncol = length(k)))
    }
    tok <- strsplit(res[rows], " ", fixed = TRUE)
    len <- lengths(tok)
    if (all(len == len[1L])) {
      ## fast path: every line has the same number of tokens
      m <- matrix(unlist(tok, use.names = FALSE), nrow = len[1L])
      out <- m[k, , drop = FALSE]
      storage.mode(out) <- "double"
      return(out)
    }
    vapply(tok, function(t) as.numeric(t[k]), numeric(length(k)))
  }
  result <- list()
  line <- 1
  stopifnot(split.char(line)[1] == "CGENERIC_BEGIN")
  line <- line + 2
  ntheta <- split(line)[3]
  line <- line + 1
  theta <- as.numeric(fields(line - 1 + seq_len(ntheta), 6))
  line <- line + ntheta + 1
  result$theta <- theta
  nelm <- split(line)[6]
  line <- line + 1
  ij <- fields(line - 1 + seq_len(nelm), c(6, 9))
  ii <- if (nelm) ij[1, ] else numeric(0)
  jj <- if (nelm) ij[2, ] else numeric(0)
  line <- line + nelm
  G <- sparseMatrix(i = ii + 1, j = jj + 1)
  G <- G + t(G)
  diag(G) <- 1
  result$graph <- G
  line <- line + 2
  stopifnot(split.char(line)[1] == "optimized")
  line <- line + 1
  qq <- as.numeric(fields(line - 1 + seq_len(nelm), 6))
  line <- line + nelm
  Q <- sparseMatrix(i = ii + 1, j = jj + 1, x = qq)
  dQ <- diag(Q)
  Q <- Q + t(Q)
  diag(Q) <- dQ
  result$Q <- Q
  line <- line + 1
  nelm <- split(line)[3]
  line <- line + 1
  mu <- as.numeric(fields(line - 1 + seq_len(nelm), 6))
  line <- line + nelm
  result$mu <- mu
  line <- line + 1
  result$log.prior <- split(line)[3]
  line <- line + 2
  result$log.norm.const <- split(line)[3]
  line <- line + 1
  stopifnot(split.char(line)[1] == "CGENERIC_END")
  result
}

p0 <- parse_cur(res_raw)
p1 <- parse_new(res_raw)
cat("parsers identical:", identical(p0, p1), " matches inla.cgeneric.q():", identical(p0, q0), "\n")
tm <- mb(parse_current = parse_cur(res_raw), parse_vectorised = parse_new(res_raw), times = 3)
tm$min <- round(tm$min / 1e3, 1)
tm$median <- round(tm$median / 1e3, 1)
names(tm)[2:3] <- c("min_ms", "median_ms")
print(tm, row.names = FALSE)
cat(sprintf("parse speed-up %.1fx\n", tm$median_ms[1] / tm$median_ms[2]))
