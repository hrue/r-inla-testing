## ----- Configuration ----------------------------------------------------------
suppressPackageStartupMessages(library(INLA))
inla.setOption(num.threads = "2:1")
repo <- "/Users/haziqj/GitHub/r-inla/.claude/worktrees/r-inla-speed-audit-42a1c5/rinla/R"
e <- new.env(parent = asNamespace("INLA"))
sys.source(file.path(repo, "cgeneric.R"), envir = e)
shlib <- "/private/tmp/claude-501/s/600391098748/scratchpad/audit/rgeneric-cgeneric-callbacks/cg/cgeneric-demo.so"
args <- commandArgs(trailingOnly = TRUE)
n <- if (length(args)) as.integer(args[1]) else 10000L

## New version: identical to the repo function except the parse section is
## vectorised (my own implementation of the proposal).
cgq_new <- e$inla.cgeneric.q
b <- as.list(body(cgq_new))
k <- which(vapply(b, function(x) any(grepl("unlink(tfile)", deparse(x), fixed = TRUE)), TRUE))
new_tail <- quote({
  res <- gsub(" +", " ", gsub("\t", "", res, fixed = TRUE), perl = TRUE)
  split.char <- function(i) strsplit(res[i], "[ ]+")[[1]]
  split <- function(i) as.numeric(split.char(i))
  block <- function(first, nrow, k) {
    rows <- first - 1L + seq_len(nrow)
    tok <- strsplit(res[rows], " ", fixed = TRUE)
    vapply(tok, function(t) as.numeric(t[k]), numeric(length(k)))
  }
  line <- 1
  stopifnot(split.char(line)[1] == "CGENERIC_BEGIN")
  line <- line + 2
  ntheta <- split(line)[3]
  line <- line + 1
  theta <- as.numeric(block(line, ntheta, 6))
  line <- line + ntheta + 1
  result$theta <- theta
  nelm <- split(line)[6]
  line <- line + 1
  ij <- matrix(block(line, nelm, c(6, 9)), nrow = 2)
  ii <- ij[1, ]
  jj <- ij[2, ]
  line <- line + nelm
  G <- sparseMatrix(i = ii + 1, j = jj + 1)
  G <- G + t(G)
  diag(G) <- 1
  result$graph <- G
  line <- line + 2
  stopifnot(split.char(line)[1] == "optimized")
  line <- line + 1
  qq <- as.numeric(block(line, nelm, 6))
  line <- line + nelm
  Q <- sparseMatrix(i = ii + 1, j = jj + 1, x = qq)
  dQ <- diag(Q)
  Q <- Q + t(Q)
  diag(Q) <- dQ
  result$Q <- Q
  line <- line + 1
  nelm <- split(line)[3]
  line <- line + 1
  mu <- as.numeric(block(line, nelm, 6))
  line <- line + nelm
  result$mu <- mu
  line <- line + 1
  result$log.prior <- split(line)[3]
  line <- line + 2
  result$log.norm.const <- split(line)[3]
  line <- line + 1
  stopifnot(split.char(line)[1] == "CGENERIC_END")
  return(result)
})
body(cgq_new) <- as.call(c(b[1:k], as.list(new_tail)[-1]))

cmodel <- e$inla.cgeneric.define(model = "inla_cgeneric_ar1_model", shlib = shlib, n = n)
t0 <- proc.time()[[3]]; q_old <- e$inla.cgeneric.q(cmodel); t_old <- proc.time()[[3]] - t0
t0 <- proc.time()[[3]]; q_new <- cgq_new(cmodel); t_new <- proc.time()[[3]] - t0
cat(sprintf("n=%d whole inla.cgeneric.q(): repo %.2f s, vectorised %.2f s, ratio %.1f, identical %s\n",
  n, t_old, t_new, t_old / t_new, identical(q_old, q_new)))
str(q_old, max.level = 1)
