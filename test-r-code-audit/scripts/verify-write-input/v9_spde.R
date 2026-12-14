## Verify finding 9: SPDE prefix copy vs rename
suppressMessages({library(INLA); library(fmesher)})
src <- "/Users/haziqj/GitHub/r-inla/.claude/worktrees/r-inla-speed-audit-42a1c5/rinla/R"
e <- new.env(parent = asNamespace("INLA"))
for (f in c("utils.R", "fmesher-io.R", "fmesher.R", "sections.R")) sys.source(file.path(src, f), envir = e)
new_copy <- function(prefix, data.dir) {
  dir.name <- dirname(prefix); file.prefix <- basename(prefix)
  d.fnm <- inla.tempfile(tmpdir = data.dir); inla.dir.create(d.fnm)
  from <- list.files(dir.name, pattern = paste0("^", file.prefix), full.names = TRUE)
  from <- from[!file.info(from)$isdir]
  to <- file.path(d.fnm, basename(from))
  ok <- suppressWarnings(file.rename(from, to))
  if (!all(ok)) { file.copy(from[!ok], d.fnm); unlink(from[!ok]) }
  paste(gsub(data.dir, "$inladatadir", d.fnm, fixed = TRUE), "/", file.prefix, sep = "")
}
environment(new_copy) <- e
write_spde <- function(spde) {
  p <- e$inla.fmesher.make.prefix(NULL, NULL)
  for (nm in c("M0", "M1", "M2", "B0", "B1", "B2", "BLC")) if (nrow(spde$param.inla[[nm]]) > 0) e$fmesher.write(e$inla.affirm.double(spde$param.inla[[nm]]), p, nm)
  p
}
set.seed(1)
for (me in c(0.02, 0.005)) {
  mesh <- fm_mesh_2d(loc.domain = matrix(c(0,0,1,0,1,1,0,1), 4, 2, byrow = TRUE), max.edge = c(me, 5 * me))
  spde <- inla.spde2.pcmatern(mesh, prior.range = c(0.1, 0.5), prior.sigma = c(1, 0.5))
  res <- list()
  for (v in c("cur", "new", "cur", "new")) {
    dd <- tempfile("data.files"); dir.create(dd)
    tw <- system.time(p <- write_spde(spde))[["elapsed"]]
    srcfiles <- list.files(dirname(p), pattern = paste0("^", basename(p)), full.names = TRUE); md5a <- unname(tools::md5sum(srcfiles))
    sz <- sum(file.info(srcfiles)$size)
    tc <- system.time(r <- if (v == "cur") e$inla.copy.dir.for.section.spde(p, dd) else new_copy(p, dd))[["elapsed"]]
    out <- list.files(dd, recursive = TRUE, full.names = TRUE)
    res[[length(res) + 1]] <- sprintf("%s mesh n=%d: f() write %.3f s, copy step %.4f s, %.1f MB, md5 same=%s, originals gone=%s, nfiles=%d", v, mesh$n, tw, tc, sz / 2^20,
      identical(sort(md5a), sort(unname(tools::md5sum(out)))), !any(file.exists(srcfiles)), length(out))
    unlink(dd, recursive = TRUE)
  }
  cat(unlist(res), sep = "\n")
}
cat("files in tempdir():", length(list.files(tempdir(), recursive = TRUE)), "\n")
