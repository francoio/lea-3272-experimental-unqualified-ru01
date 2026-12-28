# ZIP inspection is deliberately separate from the project metadata decoder.
# A member's spelling is never used as a destination until the inventory passes.
# The selection/type effects used here were reviewed for this exact source.
# Other versions need a corresponding review before this guard can be widened.
projectZipCall <- function(code)
{
    if (!identical(as.character(getNamespaceVersion(loadNamespace("zip"))), "3.0.2"))
        stop("Project ZIP safety contract is not established for this zip version.")
    previous <- options(zip_password = NULL)
    on.exit(options(previous))
    force(code)
}

projectZipDigest <- function(archive)
{
    digest <- unname(tools::md5sum(archive))
    if (length(digest) != 1L || is.na(digest))
        stop("Cannot verify the private ZIP snapshot.")
    digest
}

checkProjectZipSnapshot <- function(plan, archive, contents = FALSE)
{
    if (!identical(archive, plan$archive) ||
        !identical(projectIdentity(archive), plan$archive.identity) ||
        !identical(file.info(archive)$size, plan$archive.size) ||
        (contents && !identical(projectZipDigest(archive), plan$archive.digest)))
        stop("Private ZIP snapshot changed during verification.")
    invisible(NULL)
}

inspectProjectZip <- function(archive, root)
{
    projectPath("private", dirname(root))
    projectPath("check", root)
    if (!identical(dirname(archive), dirname(root)) || length(projectTree(root)))
        stop("ZIP preparation must use an empty owned directory and private snapshot.")
    projectMember(dirname(archive), basename(archive))
    snapshot <- list(archive = archive, archive.identity = projectIdentity(archive),
                     archive.size = file.info(archive)$size,
                     archive.digest = projectZipDigest(archive),
                     root.identity = projectIdentity(root))
    listing <- projectZipCall(zip::zip_list(archive))
    columns <- c("filename", "type", "encryption", "uncompressed_size", "compressed_size", "crc32", "offset", "permissions")
    if (!all(columns %in% names(listing)) || !nrow(listing) ||
        anyNA(listing[, columns]) ||
        any(!listing$type %in% c("file", "directory")) ||
        any(listing$encryption != "none"))
        stop("Unsupported or unverifiable ZIP member type or encryption.")

    # zip 3.0.2 searches central-directory bytes ignoring ASCII case.
    # An explicit UTF-8 listing exposes the lookup spelling for reproducible
    # UTF-8 keys. Require the normal decoded inventory to agree; do not
    # silently reinterpret names from a different historical encoding.
    keys <- projectZipCall(zip::zip_list(archive, encoding = "UTF-8"))
    if (!all(columns %in% names(keys)) || anyNA(keys[, columns]) ||
        !identical(keys[, columns[-1L]], listing[, columns[-1L]]) ||
        any(!validUTF8(keys$filename)) || any(!validUTF8(listing$filename)) ||
        !identical(enc2utf8(keys$filename), enc2utf8(listing$filename)) ||
        any(nchar(keys$filename, type = "bytes") >= 511L))
        stop("Cannot establish unambiguous ZIP member lookup names.")
    keys <- enc2utf8(keys$filename)
    native.keys <- if (.Platform$OS.type == "windows") enc2utf8(keys) else enc2native(keys)
    if (anyNA(native.keys) ||
        !identical(lapply(native.keys, charToRaw), lapply(keys, charToRaw)) ||
        anyDuplicated(chartr("ABCDEFGHIJKLMNOPQRSTUVWXYZ", "abcdefghijklmnopqrstuvwxyz", keys)))
        stop("Cannot establish distinct ZIP member lookup keys.")
    # Raw special permission bits are not returned by zip 3.0.2. The
    # extractor masks them, and LEA checks the actual objects' policies.
    names <- listing$filename
    directories <- listing$type == "directory"
    if (any(endsWith(names, "/") != directories))
        stop("Ambiguous ZIP directory member.")
    names <- sub("/$", "", names)
    projectRelative(names)
    if (any(grepl("[:[:cntrl:]]", names)) ||
        any(grepl("(^|/)[^/]*[. ](/|$)", names)) ||
        anyDuplicated(names))
        stop("Ambiguous or duplicate ZIP member name.")
    lengths <- c(listing$uncompressed_size, listing$compressed_size, listing$offset)
    if (any(!is.finite(lengths) | lengths < 0 | lengths != floor(lengths) | lengths >= 2^53) ||
        sum(listing$uncompressed_size) >= 2^53 ||
        any(listing$uncompressed_size[directories] != 0) ||
        any(listing$compressed_size == 0 & listing$uncompressed_size != 0) ||
        any(listing$uncompressed_size == 0 & as.integer(listing$crc32) != 0L) ||
        anyDuplicated(listing$offset) ||
        any(listing$offset >= snapshot$archive.size) ||
        any(listing$offset + listing$compressed_size > snapshot$archive.size))
        stop("Invalid ZIP member sizes.")
    parents <- unique(dirname(names))
    while (any(parents != ".")) {
        next.parents <- unique(c(parents, dirname(parents)))
        if (setequal(next.parents, parents))
            break
        parents <- next.parents
    }
    parents <- setdiff(parents, ".")
    if (any(parents %in% names[!directories]))
        stop("ZIP file and directory conflict.")
    # All projected paths are absent within the acquired extraction directory.
    validatePlannedPaths(file.path(root, unique(c(names, parents))))
    checkProjectZipSnapshot(snapshot, archive)
    c(snapshot, list(listing = listing, keys = keys, names = names, files = names[!directories],
                     dirs = unique(c(names[directories], parents))))
}

checkZipExtraction <- function(plan, root)
{
    checkProjectZipSnapshot(plan, plan$archive, contents = TRUE)
    actual <- projectTree(root)
    expected <- file.path(root, c(plan$files, plan$dirs))
    if (!identical(projectIdentity(root), plan$root.identity) ||
        !setequal(actual, expected) ||
        anyDuplicated(vapply(actual, projectIdentity, character(1))))
        stop("Extracted ZIP inventory differs from the authorized inventory.")
    for (path in actual)
        projectPath("policy", path)
    for (i in which(plan$listing$type == "file")) {
        path <- projectMember(root, plan$names[i])
        if (file.info(path)$size != plan$listing$uncompressed_size[i])
            stop("Extracted ZIP member size differs: ", path)
    }
    invisible(NULL)
}

exportProjectState <- function(file, type, force)
{
    state <- readProjectState(file, type)
    checkProjectOwnership(state, type)
    inputs <- projectInputs(state, type)
    checkProjectInputDimensions(state, type, inputs)
    zipfile <- paste0(setExtension(state$metadata, ""), "_", type, "Project.zip")
    checkProjectPending(state$root, c(state$metadata, state$directory, zipfile, inputs))
    preflightExternalPaths(zipfile, c(state$metadata, state$files, inputs))
    if (projectOccupied(zipfile)) {
        if (!force)
            stop("An export with the same name already exists.")
        checkProjectReplacement(zipfile)
    }
    stage <- NULL
    on.exit(if (!is.null(stage)) closeProjectStage(stage), add = TRUE)
    suspendInterrupts(stage <- newProjectStage(state$root))
    root <- file.path(stage$path, "archive")
    createProjectDirectory(root)
    proj <- state$project
    if (type != "pca")
        proj@runs <- list()
    if (type == "lfmm")
        proj@environment.file <- basename(inputs[2L])
    members <- c(state$files, inputs)
    refs <- c(substring(state$files, nchar(state$root) + 2L), basename(inputs))
    validatePlannedPaths(file.path(root, c(refs, basename(state$metadata))))
    for (i in seq_along(members)) {
        target <- file.path(root, refs[i])
        createProjectDirectory(dirname(target))
        projectCopy(members[i], target)
    }
    for (dir in state$dirs)
        createProjectDirectory(file.path(root, substring(dir, nchar(state$root) + 2L)))
    metadata <- file.path(root, basename(state$metadata))
    writeProjectData(proj, metadata)
    copied <- readProjectState(metadata, type, relocate = TRUE)
    checkProjectInputDimensions(copied, type)
    temporary <- file.path(stage$path, "export.zip")
    projectZipCall(zip::zipr(temporary,
        c(basename(state$metadata), basename(state$directory), basename(inputs)), root = root))
    verification <- file.path(stage$path, "verify")
    createProjectDirectory(verification)
    plan <- inspectProjectZip(temporary, verification)
    expected <- c(basename(metadata), refs)
    if (!setequal(plan$files, expected))
        stop("Incomplete prepared project archive.")
    extractProjectZip(temporary, plan, verification)
    checkZipExtraction(plan, verification)
    if (!sameProjectFiles(file.path(root, expected), file.path(verification, expected)))
        stop("Prepared archive contents do not match the project.")
    publishProject(stage, temporary, zipfile, if (force) zipfile else character())
    cat("An export of the ", type, " project has been created: ", zipfile, "\n", sep = "")
    invisible(zipfile)
}

importProjectState <- function(zipfile, directory, type, force)
{
    zipfile <- pathArgument(zipfile, "ZIP archive", getwd())
    if (!utils::file_test("-f", zipfile) || file.access(zipfile, 4L) != 0L)
        stop("ZIP archive is not a readable regular file.")
    zipfile <- normalizePath(zipfile, winslash = "/", mustWork = TRUE)
    root <- normalizePath(directory, winslash = "/", mustWork = TRUE)
    if (!dir.exists(root))
        stop("Invalid import directory: ", directory)
    stage <- NULL
    on.exit(if (!is.null(stage)) closeProjectStage(stage), add = TRUE)
    suspendInterrupts(stage <- newProjectStage(root))
    snapshot <- file.path(stage$path, "input.zip")
    projectCopy(zipfile, snapshot)
    work <- file.path(stage$path, "archive")
    createProjectDirectory(work)
    plan <- inspectProjectZip(snapshot, work)
    headers <- plan$files[endsWith(plan$files, paste0(".", type, "Project")) &
                          !grepl("/", plan$files, fixed = TRUE)]
    if (length(headers) != 1L)
        stop("Archive must contain exactly one project header at its root.")
    header <- headers[1L]
    tree <- paste0(basename(setExtension(header, "")), ".", type)
    if (!tree %in% plan$dirs ||
        any(!startsWith(plan$dirs, paste0(tree, "/")) & plan$dirs != tree) ||
        any(grepl("/", plan$files, fixed = TRUE) & !startsWith(plan$files, paste0(tree, "/"))))
        stop("Archive contains an unrelated project tree.")
    destination <- file.path(root, header)
    output <- file.path(root, tree)
    checkProjectPending(root, c(destination, output))
    existing <- projectOccupied(destination)
    if (existing) {
        if (!force)
            stop("A project with the same name already exists.")
        old <- readProjectState(destination, type)
        checkProjectOwnership(old, type)
        checkProjectReplacement(c(old$metadata, old$dirs, old$files))
    } else {
        checkNewPaths(c(destination, output))
    }
    # Before extracting, reject foreign top-level destinations and check
    # identity/aliases of every file that could be installed at the root.
    top <- setdiff(plan$files[!grepl("/", plan$files, fixed = TRUE)], header)
    expected.count <- if (type == "lfmm") 2L else 1L
    if (length(top) != expected.count)
        stop("Archive has unexpected root members.")
    targets <- file.path(root, top)
    checkProjectPending(root, targets)
    validatePlannedPaths(c(destination, targets,
                           file.path(root, plan$files[startsWith(plan$files, paste0(tree, "/"))])))
    if (!existing)
        validatePlannedPaths(c(destination, targets, file.path(root, plan$dirs),
                               file.path(root, plan$files[startsWith(plan$files, paste0(tree, "/"))])))
    else
        for (dir in file.path(root, plan$dirs))
            checkPathDirectory(dir, root)
    for (path in targets[projectOccupied(targets)])
        projectMember(root, basename(path))
    # Decode the header only from the verified, isolated archive snapshot.
    extractProjectZip(snapshot, plan, work, header, directories = FALSE)
    verifyProjectZipFiles(plan, work, header)
    checkProjectZipSnapshot(plan, snapshot, contents = TRUE)
    header.path <- projectMember(work, header)
    if (file.info(header.path)$size != plan$listing$uncompressed_size[match(header, plan$names)])
        stop("Extracted ZIP header differs from the inventory.")
    proj <- readProjectData(header.path, paste0(type, "Project"))
    archived.inputs <- projectLeaf(proj@input.file)
    if (getExtension(archived.inputs) != if (type == "snmf") "geno" else "lfmm")
        stop("Invalid archived genotype extension.")
    if (type == "lfmm") {
        env <- projectLeaf(proj@environment.file)
        if (getExtension(env) != "env")
            stop("Invalid archived environmental extension.")
        archived.inputs <- c(archived.inputs, env)
    }
    stem <- basename(setExtension(archived.inputs[1L], ""))
    if (type == "lfmm")
        stem <- paste0(stem, "_", basename(setExtension(archived.inputs[2L], "")))
    if (!setequal(top, archived.inputs) ||
        !identical(header, paste0(stem, ".", type, "Project")) ||
        !identical(slot(proj, paste0(type, "Project.file")), header) ||
        !identical(sub("/$", "", slot(proj, paste0(type, "Dir"))), tree))
        stop("Archive header does not match the approved member inventory.")
    authorizeArchiveMembers(proj, plan, type, header, tree, archived.inputs)
    remaining <- setdiff(plan$files, header)
    extractProjectZip(snapshot, plan, work, remaining)
    verifyProjectZipFiles(plan, work, remaining)
    checkZipExtraction(plan, work)
    staged <- readProjectState(file.path(work, header), type, relocate = TRUE)
    checkProjectOwnership(staged, type)
    inputs <- projectInputs(staged, type)
    checkProjectInputDimensions(staged, type, inputs)
    final.inputs <- file.path(root, basename(inputs))
    occupied <- projectOccupied(final.inputs)
    if (any(occupied) && !sameProjectFiles(inputs[occupied], final.inputs[occupied]))
        stop("Import input collides with a different existing file.")
    proj <- staged$project
    proj@projDir <- paste0(root, if (endsWith(root, "/")) "" else "/")
    if (type != "pca") {
        proj@runs <- list()
        # The imported copy's files are now the selected input targets.
        proj@creationTime <- Sys.time()
    }
    writeProjectData(proj, file.path(work, header))
    result <- publishProject(stage, c(inputs[!occupied], staged$directory, file.path(work, header)),
                   c(final.inputs[!occupied], output, destination),
                   if (existing) c(output, destination) else character(),
                   function() readProjectState(destination, type, dimensions = FALSE),
                   if (existing) setdiff(c(old$files, old$dirs), old$directory) else character())
    result <- result$project
    cat("The project has been imported into directory, ", root, "\n", sep = "")
    result
}

extractProjectZip <- function(archive, plan, root, files = plan$files, directories = TRUE)
{
    checkProjectZipSnapshot(plan, archive)
    projectPath("private", dirname(root))
    projectPath("check", root)
    # The only possible existing members are files from the preceding,
    # already verified header extraction. Never send directory entries to zip.
    previous <- if (directories) setdiff(plan$files, files) else character()
    if (!identical(projectIdentity(root), plan$root.identity) ||
        anyNA(files) || anyDuplicated(files) || !all(files %in% plan$files) ||
        !setequal(projectTree(root), if (length(previous)) file.path(root, previous) else character()))
        stop("Invalid private ZIP extraction inventory.")
    if (directories)
        for (dir in plan$dirs[order(nchar(plan$dirs))]) {
            createProjectDirectory(file.path(root, dir))
            projectPath("check", projectDirectory(root, dir))
        }
    if (length(files)) {
        rows <- match(files, plan$names)
        expected <- plan$listing[rows, , drop = FALSE]
        targets <- file.path(root, files)
        checkNewPaths(targets)
        for (parent in unique(dirname(files)))
            if (parent != ".")
                projectDirectory(root, parent)
        validatePlannedPaths(targets)
        result <- projectZipCall(zip::unzip(archive, files = plan$keys[rows],
                                 overwrite = FALSE, junkpaths = FALSE,
                                 exdir = root, encoding = "UTF-8"))
        columns <- c("filename", "type", "crc32", "path", "offset",
                     "compressed_size", "uncompressed_size")
        if (!is.data.frame(result) || !all(columns %in% names(result)) ||
            nrow(result) != length(rows) || anyNA(result[, columns]) ||
            !identical(result$filename, expected$filename) ||
            !identical(result$type, expected$type) ||
            !identical(as.integer(result$crc32), as.integer(expected$crc32)) ||
            !identical(result$offset, expected$offset) ||
            !identical(result$compressed_size, expected$compressed_size) ||
            !identical(result$uncompressed_size, expected$uncompressed_size))
            stop("ZIP extraction did not report the approved members.")
        for (i in seq_along(files)) {
            path <- projectMember(root, files[i])
            reported <- result$path[i]
            if (.Platform$OS.type == "windows") {
                reported <- gsub("\\", "/", reported, fixed = TRUE)
                # zip returns an extended drive path. Accept only the exact
                # alternate spelling of this already verified destination.
                if (grepl("^[A-Za-z]:/", path) && identical(reported, paste0("//?/", path)))
                    reported <- path
            }
            if (!identical(reported, path) ||
                file.info(path)$size != expected$uncompressed_size[i])
                stop("ZIP member extraction differs from the approved inventory: ", path)
            projectPath("policy", path)
        }
    }
    extracted <- c(file.path(root, if (directories) plan$files else files),
                   if (directories && length(plan$dirs)) file.path(root, plan$dirs))
    if (!setequal(projectTree(root), extracted))
        stop("Extracted ZIP inventory differs from the authorized inventory.")
    checkProjectZipSnapshot(plan, archive)
    invisible(NULL)
}

# Re-read the closed, extracted files with the existing ZIP writer. The CRC in
# this fresh private witness comes from those bytes, not the input directory
# entry or the extraction receipt. Synthetic keys avoid a second name lookup.
# Export already verifies the bytes against its original staged copies.
verifyProjectZipFiles <- function(plan, root, files)
{
    if (!length(files))
        return(invisible(NULL))
    projectPath("private", dirname(root))
    rows <- match(files, plan$names)
    if (!identical(projectIdentity(root), plan$root.identity) ||
        anyNA(rows) || anyDuplicated(files) || !all(files %in% plan$files))
        stop("Invalid ZIP content verification inventory.")
    paths <- vapply(files, function(name) projectMember(root, name), character(1))
    identities <- vapply(paths, projectIdentity, character(1))
    keys <- paste0("member-", seq_along(files))
    witness <- tempfile("verify-crc-", tmpdir = dirname(root), fileext = ".zip")
    checkNewPaths(witness)
    projectZipCall(zip::zipr(witness, files, root = root, keys = keys,
                             recurse = FALSE, include_directories = FALSE,
                             compression_level = 0L))
    projectMember(dirname(witness), basename(witness))
    listing <- projectZipCall(zip::zip_list(witness))
    columns <- c("filename", "type", "encryption", "uncompressed_size", "crc32")
    if (!all(columns %in% names(listing)) || nrow(listing) != length(files) ||
        anyNA(listing[, columns]) || anyDuplicated(listing$filename) ||
        !setequal(listing$filename, keys) || any(listing$type != "file") ||
        any(listing$encryption != "none"))
        stop("Cannot verify extracted ZIP file contents.")
    positions <- match(keys, listing$filename)
    if (!identical(listing$uncompressed_size[positions], plan$listing$uncompressed_size[rows]) ||
        !identical(as.integer(listing$crc32[positions]), as.integer(plan$listing$crc32[rows])) ||
        !identical(vapply(paths, projectIdentity, character(1)), identities))
        stop("Extracted ZIP file contents differ from the approved CRC or identity.")
    removeProjectMember(witness, projectIdentity(witness))
    invisible(NULL)
}

authorizeArchiveMembers <- function(proj, plan, type, header, tree, inputs)
{
    required <- c(header, inputs)
    optional <- character()
    if (type == "pca") {
        stem <- basename(setExtension(proj@input.file, ""))
        expected <- paste0(stem, c(".eigenvalues", ".eigenvectors", ".sdev", ".projections"))
        slots <- c("eigenvalue.file", "eigenvector.file", "sdev.file", "projection.file")
        refs <- vapply(slots, function(name) projectLeaf(slot(proj, name)), character(1))
        if (!identical(unname(refs), expected))
            stop("Invalid PCA archive references.")
        required <- c(required, file.path(tree, refs))
        optional <- file.path(tree, paste0(stem, c("tracywidom", ".tracywidom")))
    } else {
        kind <- paste0(type, "Class")
        refs <- projectRelative(slot(proj, paste0(kind, ".files")))
        if (!length(refs) || anyDuplicated(refs) ||
            any(!grepl(paste0("^K[0-9]+/run[0-9]+/[^/]+\\.", kind, "$"), refs)))
            stop("Invalid archive run references.")
        required <- c(required, file.path(tree, refs))
        base <- sub(paste0("\\.", kind, "$"), "", refs)
        if (type == "lfmm") {
            required <- c(required, file.path(tree, paste0(base, ".zscore")))
            optional <- file.path(tree, paste0(sub("_a[0-9]+(\\.[0-9]+)$", "_a\\1", base), ".dic"))
        } else {
            required <- c(required, file.path(tree, paste0(base, ".Q")),
                          file.path(tree, paste0(base, ".G")))
            optional <- file.path(tree, "masked",
                                  paste0(basename(setExtension(proj@input.file, "")), "_I.geno"))
        }
    }
    if (!all(required %in% plan$files) ||
        length(setdiff(plan$files, c(required, optional))))
        stop("Archive contains missing or unauthorized project members.")
    allowed.dirs <- unique(dirname(c(required, optional)))
    repeat {
        next.dirs <- unique(c(allowed.dirs, dirname(allowed.dirs)))
        if (setequal(next.dirs, allowed.dirs))
            break
        allowed.dirs <- next.dirs
    }
    if (length(setdiff(plan$dirs, allowed.dirs)))
        stop("Archive contains unauthorized directories.")
    invisible(NULL)
}
