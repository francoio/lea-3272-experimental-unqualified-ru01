# V2-E: ordinary single-user Windows project workflows; no ACL changes.
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 3L, .Platform$OS.type == "windows")
action <- args[1L]
root <- normalizePath(args[2L], winslash = "/", mustWork = TRUE)
fixtures <- normalizePath(args[3L], winslash = "/", mustWork = TRUE)
library(LEA)
cat("BEGIN", action, "root:", root, "\n")
stamp <- file.path(dirname(root), paste0(basename(root), "-witness.rds"))
copy_inputs <- function(names) {
    stopifnot(!length(list.files(root, all.files = TRUE, no.. = TRUE)))
    for (name in names)
        stopifnot(file.copy(file.path(fixtures, paste0(name, ".txt")),
                            file.path(root, name)))
}
hash_files <- function(paths) {
    stopifnot(length(paths) > 0L, all(file.exists(paths)), !any(dir.exists(paths)))
    hashes <- tools::md5sum(paths)
    stopifnot(!anyNA(hashes))
    hashes
}
tree_files <- function(directory) {
    stopifnot(dir.exists(directory))
    list.files(directory, recursive = TRUE, full.names = TRUE, all.files = TRUE)
}
unchanged <- function(hashes) stopifnot(identical(hash_files(names(hashes)), hashes))
clean <- function(dir = root) {
    stopifnot(!length(list.files(dir, pattern = "^\\.LEA-project-",
                                 all.files = TRUE, no.. = TRUE)))
}
lf_header <- file.path(root, "tiny_tiny.lfmmProject")
sn_header <- file.path(root, "tiny.snmfProject")
pc_header <- file.path(root, "tiny.pcaProject")
lf_input <- file.path(root, c("tiny.lfmm", "tiny.env"))
sn_input <- file.path(root, "tiny.geno")
lf_fit <- function(mode, seed) {
    lfmm(lf_input[1L], lf_input[2L], K = 2L, d = 1L, all = FALSE,
         CPU = 1L, seed = seed, iterations = 30L, burnin = 15L,
         repetitions = 1L, project = mode)
}
lf_data <- function(obj, n) {
    stopifnot(length(obj@runs) == n, identical(c(obj@n, obj@L), c(30L,48L)),
              identical(vapply(obj@runs, slot, integer(1L), name = "run"),
                        seq_len(n)))
    z <- z.scores(obj, K = 2L, d = 1L, all = FALSE, run = seq_len(n))
    stopifnot(identical(dim(z), c(48L, as.integer(n))))
    z
}
sn_fit <- function(mode, seed, entropy) {
    snmf(sn_input, K = 2L, seed = seed, iterations = 80L, CPU = 1L,
         entropy = entropy, repetitions = 1L, project = mode)
}
sn_data <- function(obj, n) {
    stopifnot(length(obj@runs) == n, identical(c(obj@n, obj@L), c(30L,48L)),
              identical(vapply(obj@runs, slot, integer(1L), name = "run"),
                        seq_len(n)))
    lapply(seq_len(n), function(run) {
        q <- Q(obj, K = 2L, run = run)
        g <- G(obj, K = 2L, run = run)
        stopifnot(identical(dim(q), c(30L, 2L)), identical(dim(g), c(144L, 2L)))
        list(Q = q, G = g)
    })
}
pc_data <- function(obj) {
    v <- obj$eigenvectors
    stopifnot(identical(dim(v), c(30L,2L)))
    list(eigenvectors = v, eigenvalues = obj$eigenvalues)
}
if (action == "lfmm-new") {
    copy_inputs(c("tiny.lfmm", "tiny.env"))
    inputs <- hash_files(lf_input)
    fit <- lf_fit("new", 42L)
    unchanged(inputs)
    saveRDS(list(data = lf_data(fit, 1L),
                 old = hash_files(c(lf_input, tree_files(file.path(root, "tiny_tiny.lfmm")))),
                 header = hash_files(lf_header)), stamp)
} else if (action == "lfmm-continue") {
    w <- readRDS(stamp)
    first <- load.lfmmProject(lf_header)
    stopifnot(identical(lf_data(first, 1L), w$data))
    unchanged(w$old); unchanged(w$header)
    cat("PASS lfmm-initial-reload\n")
    fit <- lf_fit("continue", 43L)
    z <- lf_data(fit, 2L)
    stopifnot(identical(z[, 1L, drop = FALSE], w$data))
    unchanged(w$old)
    saveRDS(list(data = z,
                 old = hash_files(c(lf_input, tree_files(file.path(root, "tiny_tiny.lfmm")))),
                 header = hash_files(lf_header)), stamp)
} else if (action == "lfmm-reload") {
    w <- readRDS(stamp)
    stopifnot(identical(lf_data(load.lfmmProject(lf_header), 2L), w$data))
    unchanged(w$old); unchanged(w$header)
} else if (action == "snmf-new") {
    copy_inputs("tiny.geno")
    inputs <- hash_files(sn_input)
    fit <- sn_fit("new", 42L, TRUE)
    unchanged(inputs)
    saveRDS(list(data = sn_data(fit, 1L),
                 old = hash_files(c(sn_input, tree_files(file.path(root, "tiny.snmf")))),
                 header = hash_files(sn_header)), stamp)
} else if (action == "snmf-continue") {
    w <- readRDS(stamp)
    first <- load.snmfProject(sn_header)
    stopifnot(identical(sn_data(first, 1L), w$data))
    unchanged(w$old); unchanged(w$header)
    cat("PASS snmf-initial-reload\n")
    fit <- sn_fit("continue", 43L, FALSE)
    values <- sn_data(fit, 2L)
    stopifnot(identical(values[1L], w$data))
    unchanged(w$old)
    saveRDS(list(data = values,
                 old = hash_files(c(sn_input, tree_files(file.path(root, "tiny.snmf")))),
                 header = hash_files(sn_header)), stamp)
} else if (action == "snmf-reload") {
    w <- readRDS(stamp)
    stopifnot(identical(sn_data(load.snmfProject(sn_header), 2L), w$data))
    unchanged(w$old); unchanged(w$header)
} else if (action == "pca-new") {
    copy_inputs("tiny.lfmm")
    input <- file.path(root, "tiny.lfmm")
    before <- hash_files(input)
    fit <- pca(input, K = 2L)
    unchanged(before)
    saveRDS(list(data = pc_data(fit),
                 old = hash_files(c(input, tree_files(file.path(root, "tiny.pca")))),
                 header = hash_files(pc_header)), stamp)
} else if (action == "pca-reload") {
    w <- readRDS(stamp)
    stopifnot(identical(pc_data(load.pcaProject(pc_header)), w$data))
    unchanged(w$old); unchanged(w$header)
} else if (action == "zip-export") {
    w <- readRDS(stamp)
    archive <- export.snmfProject(sn_header, force = FALSE)
    stopifnot(length(archive) == 1L, file.exists(archive), file.info(archive)$size > 0)
    unchanged(w$old); unchanged(w$header)
    saveRDS(list(path = archive, hash = hash_files(archive)),
            file.path(dirname(root), "archive-witness.rds"))
} else if (action == "zip-import") {
    w <- readRDS(stamp)
    archive <- readRDS(file.path(dirname(root), "archive-witness.rds"))
    dest <- file.path(dirname(root), "import")
    stopifnot(dir.exists(dest), !length(list.files(dest, all.files = TRUE, no.. = TRUE)))
    unchanged(archive$hash)
    imported <- import.snmfProject(archive$path, dest, force = FALSE)
    stopifnot(identical(sn_data(imported, 2L), w$data),
              identical(sn_data(load.snmfProject(file.path(dest, "tiny.snmfProject")), 2L), w$data))
    unchanged(archive$hash); unchanged(w$old); unchanged(w$header)
    clean(dest)
} else stop("Unknown test action: ", action)
clean()
cat("PASS", action, "\n")
