## Proposed replacements for inla.stack.compress / inla.stack.remove.unused.
## Defined in env `e2` whose parent is the INLA namespace.

## For each row of a data.frame, the index of the first row that is identical
## to it. Hash based (match()), O(nrow * ncol), no sorting, no per-row lists.
## Returns NULL when the fast path does not apply (non-atomic columns).
inla.stack.row.first <- function(data) {
  n <- nrow(data)
  if (length(data) == 0L) {
    return(NULL)
  }
  key <- NULL
  for (col in data) {
    if (!is.atomic(col) || !is.null(dim(col))) {
      return(NULL)
    }
    if (is.factor(col)) {
      ## Same as duplicated.data.frame(), which compares factor codes
      col <- as.integer(col)
    } else if (is.object(col)) {
      ## Date/POSIXct etc: compare the underlying values exactly, since
      ## match() would otherwise compare as.character() representations
      col <- unclass(col)
    }
    code <- match(col, col)
    if (is.null(key)) {
      key <- code
    } else {
      ## (n + 1)^2 < 2^53 for n < 9e7, so the combined key is exact
      key <- as.double(key) * (n + 1) + code
      key <- match(key, key)
    }
  }
  key
}

inla.stack.remove.unused <- function(stack) {
  inla.require.inherits(stack, "inla.data.stack", "'stack'")
  if (stack$effects$nrow < 2) {
    return(stack)
  }
  A <- as(as(as(stack$A, "dMatrix"), "generalMatrix"), "CsparseMatrix")
  keep <- colSums(abs(A)) != 0
  ## keep NA columns (colSums NA) as in the original (which(... == 0) skips NA)
  keep[is.na(keep)] <- TRUE
  ncol.A <- sum(keep)
  index.new <- rep(NA_integer_, length(keep))
  index.new[keep] <- seq_len(ncol.A)
  for (k in seq_along(stack$effects$index)) {
    stack$effects$index[[k]] <- index.new[stack$effects$index[[k]]]
  }
  if (!all(keep)) {
    A <- A[, keep, drop = FALSE]
  }
  A@Dimnames <- list(NULL, NULL)
  stack$A <- A
  stack$effects$data <- stack$effects$data[keep, , drop = FALSE]
  stack$effects$nrow <- ncol.A
  stack
}

inla.stack.compress <- function(stack, remove.unused = TRUE) {
  inla.require.inherits(stack, "inla.data.stack", "'stack'")
  if (stack$effects$nrow < 2) {
    return(stack)
  }
  first <- inla.stack.row.first(stack$effects$data)
  if (is.null(first)) {
    ## fall back to the original implementation
    return(e$inla.stack.compress(stack, remove.unused = remove.unused))
  }
  keep <- first == seq_along(first)
  ncol.A <- sum(keep)
  index.new <- cumsum(keep)[first]
  for (k in seq_along(stack$effects$index)) {
    stack$effects$index[[k]] <- index.new[stack$effects$index[[k]]]
  }
  A <- inla.as.dgTMatrix(stack$A)
  stack$A <- sparseMatrix(
    i = A@i + 1L,
    j = index.new[A@j + 1L],
    x = A@x,
    dims = c(nrow(A), ncol.A)
  )
  stack$effects$data <- stack$effects$data[keep, , drop = FALSE]
  stack$effects$nrow <- ncol.A
  if (remove.unused) {
    inla.stack.remove.unused(stack)
  } else {
    stack
  }
}
