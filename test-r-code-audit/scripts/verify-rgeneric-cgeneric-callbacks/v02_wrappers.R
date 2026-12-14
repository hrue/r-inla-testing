## Variants of inla.rgeneric.wrapper written for verification. Each is a
## closure created with local() so that its state travels into the RData file.

## memo only: exact repository/installed wrapper behind a k-entry theta memo
make_memo <- function(size = 2L) {
  local({
    qmemo <- new.env()
    hits <- 0L
    function(cmd, model, theta = NULL) {
      if (cmd == "Q") {
        for (m in qmemo[[model]]) {
          if (identical(m$theta, theta)) {
            hits <<- hits + 1L
            return(m$result)
          }
        }
      }
      result <- INLA::inla.rgeneric.wrapper(cmd, model, theta)
      if (cmd == "Q") {
        assign(model, c(list(list(theta = theta, result = result)), head(qmemo[[model]], size - 1L)),
          envir = qmemo)
      }
      result
    }
  })
}
