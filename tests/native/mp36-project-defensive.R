# Prepared for MP3.6 STOP 3 only. Run in an authorized confined disposable
# candidate and private synthetic root, never by the ordinary STOP 2 runner.
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) >= 1L, dir.exists(args[1L]))
root <- normalizePath(args[1L], winslash = "/", mustWork = TRUE)
stopifnot(!length(list.files(root, all.files = TRUE, no.. = TRUE)))
library(LEA)
hash <- function(path) unname(tools::md5sum(path))
failure <- function(expr, pattern) {
    condition <- tryCatch(force(expr), error = identity)
    stopifnot(inherits(condition, "error"), grepl(pattern, conditionMessage(condition)))
    cat(conditionMessage(condition), "\n")
}

# Real native exclusive move / nonempty rmdir refusals on owned synthetic data.
dir <- file.path(root, "owned")
stopifnot(dir.create(dir, mode = "0700"))
a <- file.path(dir, "a")
b <- file.path(dir, "b")
writeLines("keep a", a)
writeLines("keep b", b)
before <- hash(c(a, b))
failure(LEA:::projectPath("move", a, b, LEA:::projectIdentity(a)), "occupied")
failure(LEA:::projectPath("rmdir", dir, identity = LEA:::projectIdentity(dir)), "Cannot remove empty")
stopifnot(identical(hash(c(a, b)), before))
failure(LEA:::projectPath("rmdir", dir, identity = "incorrect"), "identity has changed")
stopifnot(identical(hash(c(a, b)), before))

# Terminal verification error, after actual checked moves. This is a controlled
# R-level failure of the publication boundary, not a native I/O fault injection.
stage <- LEA:::newProjectStage(root)
source <- file.path(stage$path, "prepared")
writeLines("replacement", source)
old.hash <- hash(a)
failure(LEA:::publishProject(stage, source, a, replace = a,
                              verify = function() stop("MP36 terminal verification witness")),
        "MP36 terminal verification witness")
stopifnot(identical(hash(a), old.hash), identical(readLines(source), "replacement"),
          !stage$keep, !file.exists(file.path(stage$path, "publication-pending")))
LEA:::closeProjectStage(stage)

# Inert expression: no evaluation, including the remove path.
bad <- file.path(root, "bad.pcaProject")
writeLines('quote("not a project record")', bad)
before <- hash(c(a, b, bad))
failure(load.pcaProject(bad), "Unsupported project metadata")
failure(remove.pcaProject(bad), "Unsupported project metadata")
stopifnot(identical(hash(c(a, b, bad)), before))

# Additional hostile ZIP fixtures are created independently by the approved
# STOP 3 runner and supplied by path after the case inventory is authenticated.
if (length(args) > 1L) {
    output <- file.path(root, "archive-destination")
    stopifnot(dir.create(output))
    for (archive in args[-1L]) {
        before <- list.files(output, all.files = TRUE, recursive = TRUE, include.dirs = TRUE)
        archive.hash <- hash(archive)
        result <- tryCatch(import.pcaProject(archive, output, force = TRUE), error = identity)
        stopifnot(inherits(result, "error"),
                  identical(list.files(output, all.files = TRUE, recursive = TRUE,
                                       include.dirs = TRUE), before),
                  identical(hash(archive), archive.hash))
        cat(basename(archive), conditionMessage(result), "\n")
    }
}

# A stale header cannot select or delete an old-root project after relocation.
# Construct a valid minimal PCA layout using inert data, no scientific fit.
old.root <- file.path(root, "old")
other.root <- file.path(root, "relocated")
stopifnot(dir.create(old.root), dir.create(other.root))
old.tree <- file.path(old.root, "g.pca")
stopifnot(dir.create(old.tree))
for (leaf in c("eigenvalues", "eigenvectors", "sdev", "projections"))
    writeLines(c("1", "1"), file.path(old.tree, paste0("g.", leaf)))
writeLines(c("0", "1"), file.path(old.root, "g.lfmm"))
object <- new("pcaProject", projDir = paste0(old.root, "/"), pcaDir = "g.pca/",
              n = 2L, L = 1L, K = 1L, center = TRUE, scale = FALSE,
              pcaProject.file = "g.pcaProject", input.file = "g.lfmm",
              eigenvalue.file = "g.eigenvalues", eigenvector.file = "g.eigenvectors",
              sdev.file = "g.sdev", projection.file = "g.projections")
header <- file.path(old.root, "g.pcaProject")
dput(object, header)
stale <- file.path(other.root, "g.pcaProject")
stopifnot(file.copy(header, stale))
before <- tools::md5sum(c(header, list.files(old.tree, full.names = TRUE), stale))
failure(load.pcaProject(stale), "owning directory")
failure(remove.pcaProject(stale), "owning directory")
stopifnot(identical(tools::md5sum(names(before)), before))

# Real exclusive rename refusal in the recovery phase: a deliberately
# introduced foreign file blocks restoration, and must survive unchanged.
stage <- LEA:::newProjectStage(root)
source <- file.path(stage$path, "prepared")
writeLines("replacement", source)
old.hash <- hash(a)
failure(LEA:::publishProject(stage, source, a, replace = a, verify = function() {
    # Move the newly published file back to preparation, then introduce an
    # obstacle at the old name. The recovery attempt must not overwrite it.
    LEA:::projectPath("move", a, source, LEA:::projectIdentity(a))
    writeLines("foreign obstacle", a)
    stop("MP36 secondary recovery witness")
}), "MP36 secondary recovery witness")
stopifnot(stage$keep, identical(readLines(a), "foreign obstacle"),
          file.exists(file.path(stage$path, "publication-pending")))
backup <- list.files(stage$path, pattern = "^backup-", full.names = TRUE)
stopifnot(length(backup) == 1L, identical(hash(file.path(backup, "1")), old.hash))
cat("Unresolved recovery retained at", stage$path, "\n")

# Recovery marker covers a child destination, even when requested through the
# owning project or through an equivalent relative spelling.
pending <- LEA:::newProjectStage(old.root)
marker <- file.path(pending$path, "publication-pending")
cache <- file.path(old.tree, "g.tracywidom")
writeLines(encodeString(cache, quote = '"'), marker)
before <- tools::md5sum(c(header, list.files(old.tree, full.names = TRUE), marker))
failure(remove.pcaProject(file.path(old.root, ".", basename(header))), "recovery is unresolved")
failure(export.pcaProject(header), "recovery is unresolved")
failure(tracy.widom(object), "recovery is unresolved")
failure(LEA:::checkProjectPending(old.root, file.path(old.root, "g.pca", "..", "g.pca",
                                                     basename(cache))), "recovery is unresolved")
stopifnot(identical(tools::md5sum(names(before)), before), !file.exists(cache))
if (file.exists(file.path(old.root, "G.PCAPROJECT")))
    failure(LEA:::checkProjectPending(old.root, file.path(old.root, "G.PCA", "G.TRACYWIDOM")),
            "recovery is unresolved")
# An unrelated sibling must not be blocked.
LEA:::checkProjectPending(old.root, file.path(old.root, "unrelated.zip"))
LEA:::removeProjectMember(marker, LEA:::projectIdentity(marker))
LEA:::closeProjectStage(pending)

# A parent that is writable by ordinary POSIX mode checks but has a special
# access policy is rejected before the first scientific dispatch or RNG draw.
if (.Platform$OS.type != "windows") {
    fit.root <- file.path(root, "parent-policy")
    stopifnot(dir.create(fit.root, mode = "0700"))
    genotype <- file.path(fit.root, "g.lfmm")
    environment <- file.path(fit.root, "g.env")
    writeLines(rep("0 1", 4L), genotype)
    writeLines(rep("1", 4L), environment)
    lf <- LEA::lfmm
    dispatch <- new.env(parent = base::environment(lf))
    dispatch$.C <- function(...) stop("unexpected scientific dispatch")
    base::environment(lf) <- dispatch
    # Acquire one legitimate project with a narrow synthetic dispatch.
    dispatch$.C <- function(routine, ...) {
        args <- list(...)
        stopifnot(identical(routine, "R_LFMM"))
        writeLines(rep("1 1 1", 2L), paste0(args[[2L]], "_s1.1.zscore"))
        writeLines("DIC fixture", paste0(args[[2L]], "_s1.1.dic"))
        args$n <- 4L
        args$L <- 2L
        args$D <- 1L
        args
    }
    lf(genotype, environment, K = 1L, d = 1L, seed = 217L)
    parent <- file.path(fit.root, "g_g.lfmm", "K1")
    stopifnot(Sys.chmod(parent, "2700", use_umask = FALSE))
    if (bitwAnd(as.integer(file.info(parent)$mode), 1024L) != 0L) {
        dispatch$.C <- function(...) stop("unexpected scientific dispatch")
        set.seed(123L)
        rng <- .Random.seed
        paths <- list.files(fit.root, recursive = TRUE, full.names = TRUE)
        before <- tools::md5sum(paths)
        failure(lf(genotype, environment, K = 1L, d = 1L, seed = 217L),
                "Cannot establish project access protection")
        stopifnot(identical(.Random.seed, rng), identical(tools::md5sum(paths), before),
                  !dir.exists(file.path(parent, "run2")))
    }
    stopifnot(Sys.chmod(parent, "0700", use_umask = FALSE))
}

# A6 S2-P01: ZIP selection is ASCII-case-insensitive even when the underlying
# filesystem distinguishes names. Build the two keys from different files.
(function() {
    ambient <- function() stop("ZIP password callback must not be evaluated")
    previous <- options(zip_password = ambient)
    on.exit(options(previous), add = TRUE)
    failure(LEA:::projectZipCall(stop("A6 option restoration witness")), "A6 option restoration witness")
    stopifnot(identical(getOption("zip_password"), ambient))
    owned <- LEA:::newProjectStage(root)
    on.exit(LEA:::closeProjectStage(owned), add = TRUE)
    input <- file.path(owned$path, "input")
    output <- file.path(owned$path, "output")
    stopifnot(dir.create(input), dir.create(output))
    writeLines("first", file.path(input, "one"))
    writeLines("second", file.path(input, "two"))
    archive <- file.path(owned$path, "aliases.zip")
    LEA:::projectZipCall(zip::zipr(archive, c("one", "two"), root = input,
                                  keys = c("member", "MEMBER")))
    before <- hash(archive)
    failure(LEA:::inspectProjectZip(archive, output), "distinct ZIP member lookup keys")
    stopifnot(!length(list.files(output, all.files = TRUE, no.. = TRUE)),
              identical(hash(archive), before))

    # A same-size synthetic change to an already extracted file must fail the
    # closed-file CRC oracle, even though its extraction receipt is unchanged.
    archive <- file.path(owned$path, "ordinary.zip")
    LEA:::projectZipCall(zip::zipr(archive, "one", root = input))
    before <- hash(archive)
    plan <- LEA:::inspectProjectZip(archive, output)
    LEA:::extractProjectZip(archive, plan, output)
    LEA:::verifyProjectZipFiles(plan, output, "one")
    path <- file.path(output, "one")
    size <- file.info(path)$size
    writeLines("other", path)
    stopifnot(identical(file.info(path)$size, size))
    failure(LEA:::verifyProjectZipFiles(plan, output, "one"), "approved CRC or identity")
    stopifnot(identical(hash(archive), before))
})()
