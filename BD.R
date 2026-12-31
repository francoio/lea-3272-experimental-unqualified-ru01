# Rscript --vanilla, private empty NTFS directory with ordinary inherited ACLs.
require_setup <- function(ok, detail) {
  if (!isTRUE(ok)) stop("INCONCLUSIF — ", detail, call. = FALSE)
}
begin <- function(label) cat("DEBUT", label, "\n")
success <- function(label) cat("SUCCES", label, "\n")
acl <- function(path, ...) {
  args <- c(shQuote(chartr("/", "\\", path)), ...)
  cat("icacls", args, "\n")
  lines <- system2("icacls", args, stdout = TRUE, stderr = TRUE)
  cat(lines, sep = "\n")
  require_setup(is.null(attr(lines, "status")) && length(lines) > 0L,
                paste("icacls", path))
  lines
}
library(LEA)
root <- normalizePath(commandArgs(TRUE)[1], winslash = "/", mustWork = TRUE)
entries <- function(path) sort(list.files(path, all.files = TRUE, no.. = TRUE))
require_setup(.Platform$OS.type == "windows" && dir.exists(root) && !length(entries(root)),
              "répertoire Windows privé vide requis")
if (commandArgs(TRUE)[2] == "vcf")
  fixture <- normalizePath(commandArgs(TRUE)[3], winslash = "/", mustWork = TRUE)
setwd(root)
writeLines(c("01", "12"), "x.geno")
writeLines(c("0 1", "1 2"), "x.lfmm")
writeLines(c("F A 0 0 1 1 A A C T", "F B 0 0 2 1 A C T T"), "x.ped")
writeLines(as.character(4:1), "x.eigenvalues")
jobs <- list(
  function(out) geno2lfmm("x.geno", out),
  function(out) lfmm2geno("x.lfmm", out),
  function(out) ped2geno("x.ped", out),
  function(out) ped2lfmm("x.ped", out),
  function(out) .C("R_createDataSet", "x.geno", 42L, 0.5, out, PACKAGE = "LEA"),
  function(out) .C("R_tracyWidom", "x.eigenvalues", out, PACKAGE = "LEA")
)
bytes <- function(path) readBin(path, "raw", n = file.size(path))
labels <- c("geno2lfmm", "lfmm2geno", "ped2geno", "ped2lfmm",
            "R_createDataSet", "R_tracyWidom")

case <- commandArgs(TRUE)[2]
if (case %in% labels) for (i in match(case, labels)) {
  begin(labels[i])
  out <- paste0("out.", c("lfmm", "geno", "geno", "lfmm", "geno", "tracywidom")[i])
  run <- jobs[[i]]
  set.seed(42L)
  run(out)
  reference <- bytes(out)
  before <- entries(".")
  stopifnot(length(reference) > 0L)
  writeLines("previous", out)
  bytes_previous <- bytes(out)
  if (i <= 4L) {
    skip <- list(geno2lfmm, lfmm2geno, ped2geno, ped2lfmm)[[i]]
    skip(c("x.geno","x.lfmm","x.ped","x.ped")[i], out, force = FALSE)
    stopifnot(identical(bytes(out), bytes_previous))
  }
  prior <- acl(out)
  set.seed(42L)
  run(out)
  stopifnot(identical(acl(out), prior))
  stopifnot(identical(bytes(out), reference), identical(entries("."), before))
  stopifnot(file.remove(out))
  success(labels[i])
}


if (case == "vcf") {
  stopifnot(file.copy(fixture, "small.vcf"))
  vcf2lfmm("small.vcf")
  original <- bytes("small.lfmm")
  writeLines("old", "small.lfmm")
  vcf2lfmm("small.vcf")
  stopifnot(length(original)>0, identical(original, bytes("small.lfmm")))
}
if (case %in% c("stream","acl")) {
  kind <- case
  out <- "protected.geno"
  begin(kind)
  writeLines("previous", out)
  if (kind == "stream") {
    writeLines("witness", "protected.geno:extra")
    require_setup(identical(readLines("protected.geno:extra"), "witness"), "flux NTFS")
  } else {
    inherited <- acl(out)
    require_setup(any(grepl("(I)", inherited, fixed = TRUE)), "ACE héritées absentes")
    # Disable inheritance and copy inherited ACEs as explicit entries.
    acl(out, "/inheritance:d")
  }
  prior <- acl(out)
  if (kind == "acl")
    require_setup(!any(grepl("(I)", prior, fixed = TRUE)) &&
                  identical(gsub("(I)", "", inherited, fixed = TRUE), prior),
                  "conversion des ACE héritées en ACE explicites non établie")
  before <- entries(".")
  keep <- bytes(out)
  set.seed(42L)
  seed <- .Random.seed
  err <- tryCatch(jobs[[5]](out), error = identity)
  print(err)
  stopifnot(inherits(err, "error"),
            grepl("prepare output replacement", conditionMessage(err)),
            identical(.Random.seed, seed), identical(bytes(out), keep),
            identical(entries("."), before), identical(acl(out), prior))
  if (kind == "stream")
    stopifnot(identical(readLines("protected.geno:extra"), "witness"))
  stopifnot(file.remove(out))
  success(kind)
}


if (case %in% c("rollback","publish","reader")) {
  if (case == "reader") {
    acl(root, "/grant", shQuote("*S-1-1-0:(OI)(CI)RX"))
    require_setup(dir.create("probe"), "témoin RX")
    require_setup(any(grepl("(I)(OI)(CI)(RX)", acl("probe"), fixed=TRUE)), "RX hérité")
  }
stopifnot(dir.create("owned"))
a <- file.path(root, "owned", "a")
writeLines("old", a)
for (rollback in (case == "rollback")) {
  label <- if (rollback) "restauration" else "publication"
  begin(label)
  stage <- LEA:::newProjectStage(root)
  acl(stage$path)
  prepared <- file.path(stage$path, "prepared")
  writeLines("replacement", prepared)
  verify <- function() {
    backup <- list.files(stage$path, "^backup-", full.names = TRUE)
    stopifnot(length(backup) == 1L)
    acl(backup)
    acl(file.path(backup, "1"))
    stopifnot(identical(readLines(file.path(backup, "1")), "old"),
              identical(readLines(a), "replacement"),
              file.exists(file.path(stage$path, "publication-pending")))
    if (rollback) stop("terminal witness")
    TRUE
  }
  result <- tryCatch(LEA:::publishProject(stage, prepared, a, replace = a,
                                           verify = verify), error = identity)
  if (inherits(result, "error")) print(result)
  if (rollback) {
    stopifnot(inherits(result, "error"), conditionMessage(result) == "terminal witness",
              identical(readLines(a), "old"), identical(readLines(prepared), "replacement"))
  } else {
    stopifnot(!inherits(result, "error"), identical(readLines(a), "replacement"),
              !file.exists(prepared), !length(list.files(stage$path, "^backup-")))
  }
  stopifnot(!stage$keep, !file.exists(file.path(stage$path, "publication-pending")))
  LEA:::closeProjectStage(stage)
  stopifnot(!dir.exists(stage$path))
  success(label)
}


}
if (case == "unsafe") {
begin("stage inadmissible")
require_setup(dir.create("unsafe"), "création fixture")
acl("unsafe", "/grant", shQuote("*S-1-1-0:(OI)(CI)M"))
unsafe <- normalizePath("unsafe", winslash = "/")
fixture <- acl(unsafe)
require_setup(any(grepl("(OI)(CI)(M)", fixture, fixed = TRUE)), "ACE Modify transmissible")
probe <- file.path(unsafe, "probe")
require_setup(dir.create(probe), "création témoin")
child <- acl(probe)
require_setup(any(grepl("(I)(OI)(CI)(M)", child, fixed = TRUE)), "Modify hérité")
require_setup(!length(entries(probe)) &&
              unlink(probe, recursive = TRUE) == 0L &&
              !dir.exists(probe), "retrait témoin")
denial <- tryCatch(LEA:::newProjectStage(unsafe), error = identity)
stopifnot(inherits(denial, "error"))
message <- chartr("\\", "/", conditionMessage(denial))
cat(message, "\n")
prefix <- paste0("Cannot establish temporary directory protection: ", unsafe, "/.LEA-project-")
stopifnot(startsWith(message, prefix), nchar(message) > nchar(prefix), !length(entries(unsafe)))
success("stage inadmissible")
}
