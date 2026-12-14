## Benchmark: inla.copy.dir.for.section.spde() (sections.R:2076-2092). f() writes the
## SPDE matrices flat into tempdir() as <prefix>M0, <prefix>M1, ...; the section writer
## then lists tempdir() *recursively*, copies the matches into data.dir and deletes
## the originals. Proposed: non-recursive listing + file.rename() (move), with a
## file.copy() fallback when rename fails (different file systems).
source("/private/tmp/claude-501/s/600391098748/scratchpad/audit/write-input/common.R")
suppressMessages(library(fmesher))
e <- load_repo(c("utils.R", "sections.R", "fmesher-io.R", "fmesher.R"))
e$copy_spde_new <- function(prefix, data.dir) {
    dir.name <- dirname(prefix)
    file.prefix <- basename(prefix)
    d.fnm <- inla.tempfile(tmpdir = data.dir)
    inla.dir.create(d.fnm)
    from <- list.files(dir.name, pattern = paste("^", file.prefix, sep = ""), full.names = TRUE)
    from <- from[!file.info(from)$isdir]
    to <- file.path(d.fnm, basename(from))
    ok <- suppressWarnings(file.rename(from, to))
    if (!all(ok)) {
        file.copy(from[!ok], d.fnm)
        unlink(from[!ok])
    }
    rdir <- gsub(data.dir, "$inladatadir", d.fnm, fixed = TRUE)
    paste(rdir, "/", file.prefix, sep = "")
}
environment(e$copy_spde_new) <- e

set.seed(1)
mesh <- fm_mesh_2d(loc.domain = matrix(c(0,0,1,0,1,1,0,1), 4, 2, byrow = TRUE), max.edge = c(0.005, 0.05))
spde <- inla.spde2.matern(mesh)
cat("mesh nodes:", mesh$n, "\n")
write_spde <- function() {
    prefix <- e$inla.fmesher.make.prefix(NULL, NULL)
    for (nm in c("M0", "M1", "M2", "B0", "B1", "B2", "BLC"))
        if (nrow(spde$param.inla[[nm]]) > 0) e$fmesher.write(e$inla.affirm.double(spde$param.inla[[nm]]), prefix, nm)
    prefix
}
## clutter tempdir like a raster/terra-heavy session would
clutter <- file.path(tempdir(), "clutter"); dir.create(clutter)
for (nfiles in c(0, 20000)) {
  if (nfiles > 0) for (d in 1:20) { dd <- file.path(clutter, d); dir.create(dd); file.create(file.path(dd, paste0("tile", 1:(nfiles / 20), ".tif"))) }
  res <- list()
  for (impl in c("current", "new")) {
    dd <- tempfile("spde", tmpdir = wd_root); dir.create(dd)
    tt <- numeric(3); files <- NULL
    for (r in 1:3) {
      p <- write_spde()
      tt[r] <- system.time(out <- if (impl == "current") e$inla.copy.dir.for.section.spde(p, dd) else e$copy_spde_new(p, dd))[["elapsed"]]
      stopifnot(length(list.files(dirname(p), pattern = paste0("^", basename(p)))) == 0)   # originals gone
    }
    fl <- list.files(dd, recursive = TRUE, full.names = TRUE)
    res[[impl]] <- list(t = median(tt), md5 = sort(unname(tools::md5sum(fl))), n = length(fl), mb = sum(file.info(fl)$size) / 3 / 2^20)
    unlink(dd, recursive = TRUE)
  }
  stopifnot(identical(res$current$md5, res$new$md5))
  cat(sprintf("tempdir clutter %5d files: current %.3f s, rename+flat listing %.3f s (x%.0f); %d files, %.1f MB per spde term, contents identical\n",
              nfiles, res$current$t, res$new$t, res$current$t / res$new$t, res$current$n / 3, res$current$mb))
}
unlink(clutter, recursive = TRUE)
