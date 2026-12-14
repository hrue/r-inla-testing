source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/stack-spde/setup.R")
## Proposed: strsplit() is already vectorised; one call instead of one per name
inla.regex.match.vec <- function(x, match) {
  vapply(strsplit(x, match), function(s) s[1L], "") == ""
}
## edge cases first
xs <- c("tau.1", "kappa.1", "", NA, "theta.1", "variance.nominal.3", "range.nominal.10", "tau.", "atau.1")
for (m in c("theta\\.[^ ]+$", "tau\\.[^ ]+$", "kappa\\.[^ ]+$", "variance.nominal\\.[^ ]+$", "range.nominal\\.[^ ]+$",
            "Theta[^ ]+ for field$", "a*", "")) {
  old <- unname(sapply(xs, e$inla.regex.match, match = m))
  new <- inla.regex.match.vec(xs, m)
  if (!identical(old, new)) cat("MISMATCH for", m, ":", old, "|", new, "\n")
}
for (n.spde in c(5000, 50000)) {
  nm <- c(paste0("theta.", 1:3), paste0("tau.", 1:n.spde), paste0("kappa.", 1:n.spde),
          paste0("variance.nominal.", 1:n.spde), paste0("range.nominal.", 1:n.spde))
  M <- matrix(rnorm(length(nm) * 6), length(nm), 6, dimnames = list(nm, NULL))
  L <- setNames(vector("list", length(nm)), nm)
  pats <- c("theta\\.[^ ]+$", "tau\\.[^ ]+$", "kappa\\.[^ ]+$", "variance.nominal\\.[^ ]+$", "range.nominal\\.[^ ]+$")
  old_all <- function() lapply(pats, function(p) list(e$inla.extract.el(M, p), e$inla.extract.el(L, p)))
  new_all <- function() lapply(pats, function(p) list(M[inla.regex.match.vec(rownames(M), p), , drop = FALSE],
                                                      L[inla.regex.match.vec(names(L), p)]))
  ok <- identical(old_all(), new_all())
  cmp(sprintf("spde2.result extract (BLC rows=%d)", length(nm)), old_all, new_all, ok, reps = 1)
}
