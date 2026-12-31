# Prepared for STOP 2, two separate authorized R processes on an identified
# noninstrumented candidate. No execution as part of STOP 1.
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 3L, args[1L] %in% c("prepare", "reload"),
          dir.exists(args[2L]), dir.exists(args[3L]))
root <- normalizePath(args[2L], winslash = "/", mustWork = TRUE)
fixtures <- normalizePath(args[3L], winslash = "/", mustWork = TRUE)
library(LEA)
if (args[1L] == "prepare") {
    stopifnot(!length(list.files(root, all.files = TRUE, no.. = TRUE)))
    for (name in c("tiny.geno", "tiny.lfmm", "tiny.env"))
        stopifnot(file.copy(file.path(fixtures, paste0(name, ".txt")), file.path(root, name)))
    lfmm(file.path(root, "tiny.lfmm"), file.path(root, "tiny.env"), K = 2L,
         all = TRUE, seed = 42L, iterations = 30L, burnin = 15L)
    input <- file.path(root, "tiny.geno")
    first <- snmf(input, K=2L, entropy=TRUE, seed=42L, CPU=1L,
                  iterations=80L, project="new")
    prior <- list.files(file.path(root,"tiny.snmf"),recursive=TRUE,full.names=TRUE)
    stopifnot(length(prior)>0)
    hashes <- tools::md5sum(prior)
    continued <- snmf(input, K=2L, entropy=FALSE, seed=c(42L,43L),
                      iterations=80L, CPU=1L, project="continue", repetitions=2L)
    stopifnot(identical(continued@runs[[1]], first@runs[[1]]),
              identical(hashes, tools::md5sum(prior)),
              identical(vapply(continued@runs,slot,integer(1),name="run"),1:3))
    pca(file.path(root, "tiny.lfmm"), K = 2L)
    paths <- list.files(root, recursive = TRUE, full.names = TRUE)
    saveRDS(tools::md5sum(paths), file.path(root, "reload-oracle.rds"))
} else {
    oracle <- readRDS(file.path(root, "reload-oracle.rds"))
    stopifnot(identical(tools::md5sum(names(oracle)), oracle))
    lf <- load.lfmmProject(file.path(root, "tiny_tiny.lfmmProject"))
    sn <- load.snmfProject(file.path(root, "tiny.snmfProject"))
    pc <- load.pcaProject(file.path(root, "tiny.pcaProject"))
    stopifnot(identical(c(lf@n, lf@L, lf@D), c(30L, 48L, 2L)),
              length(lf@runs) == 2L, all(lf@all), identical(lf@d, 1:2),
              identical(dim(z.scores(lf, K = 2L, d = 1L, all = TRUE)), c(48L, 1L)),
              length(sn@runs) == 3L, identical(c(sn@n, sn@L), c(30L, 48L)),
              identical(dim(Q(sn, K = 2L, run = 2L)), c(30L, 2L)),
              identical(dim(G(sn, K = 2L, run = 2L)), c(144L, 2L)),
              identical(dim(pc$eigenvectors), c(30L, 2L)))
    for (obj in list(lf, sn, pc))
        stopifnot(identical(obj@projDir, paste0(root, "/")))
    stopifnot(identical(tools::md5sum(names(oracle)), oracle))
    cat("MP3.6 separate-process reload witness satisfied\n")
}

if (args[1] == "reload") {
    archive <- export.snmfProject(file.path(root,"tiny.snmfProject"))
    destination <- file.path(root,"import")
    stopifnot(dir.create(destination))
    imported <- import.snmfProject(archive,destination)
    for (run in 1:3)
        stopifnot(identical(Q(imported,K=2L,run=run),Q(sn,K=2L,run=run)),
                  identical(G(imported,K=2L,run=run),G(sn,K=2L,run=run)))
}
