source("helpers.R")
e <- new.env(parent = asNamespace("INLA"))
sys.source(file.path(repo, "sm.R"), envir = e)
p <- new.env(parent = asNamespace("INLA"))
sys.source("proposed_wrapper.R", envir = p)
A <- sparseMatrix(i = c(1, 1, 2, 3, 3, 2), j = c(1, 1, 3, 3, 2, 2), x = c(1, 2, 0, 4, 5, 6), repr = "T")
res <- A; diag(res) <- 1
print(class(res)); 
G <- e$inla.as.sparse(res)
idx <- which(G@i <= G@j)
g0 <- c(dim(G)[1L], length(idx), G@i[idx], G@j[idx])
ga <- p$rgeneric.graph.A(A)
str(g0); str(ga); print(all.equal(g0, ga)); print(identical(as.numeric(g0), ga))
