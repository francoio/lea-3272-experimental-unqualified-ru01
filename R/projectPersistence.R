# Private project publication helpers. The native operation checks identities,
# access policy and exclusive moves; the ordered recovery belongs to the caller.
projectPath <- function(operation, path, destination = "", identity = "")
    .Call(R_lea_project_path, operation, nativePath(path),
          if (nzchar(destination)) nativePath(destination) else "", identity)

projectIdentity <- function(path)
    projectPath("identity", path)

projectOccupied <- function(path)
    file.exists(path) | dir.exists(path) | pathLink(path)

# Resolve existing ancestors before comparing destinations, including absent leaves.
projectDestination <- function(path)
{
    path <- pathArgument(path, "Project destination", getwd())
    missing <- character()
    while (!projectOccupied(path)) {
        parent <- dirname(path)
        if (identical(parent, path) || basename(path) %in% c(".", ".."))
            stop("Unverifiable project destination: ", path)
        missing <- c(basename(path), missing)
        path <- parent
    }
    path <- normalizePath(path, winslash = "/", mustWork = TRUE)
    if (length(missing))
        path <- do.call(file.path, as.list(c(path, missing)))
    path
}

sameProjectDestination <- function(first, second)
{
    if (identical(first, second))
        return(TRUE)
    present <- projectOccupied(c(first, second))
    if (all(present))
        return(identical(projectIdentity(first), projectIdentity(second)))
    if (any(dir.exists(c(first, second))))
        return(FALSE)
    tryCatch({
        validatePlannedPaths(c(first, second))
        FALSE
    }, error = function(e) {
        if (identical(conditionMessage(e), "Planned filenames must be distinct."))
            return(TRUE)
        stop("Unverifiable recovery destination: ", conditionMessage(e))
    })
}

projectDestinationsOverlap <- function(first, second, root)
{
    ancestors <- function(path) {
        result <- path
        while (!identical(path, root)) {
            parent <- dirname(path)
            if (identical(parent, path) || identical(parent, root) ||
                identical(dirname(parent), parent))
                break
            result <- c(result, parent)
            path <- parent
        }
        result
    }
    any(vapply(ancestors(first), sameProjectDestination, logical(1), second = second)) ||
        any(vapply(ancestors(second), sameProjectDestination, logical(1), second = first))
}

checkProjectPending <- function(root, target)
{
    root <- normalizePath(root, winslash = "/", mustWork = TRUE)
    # A nested destination can be inside an unresolved publication whose
    # marker belongs to an ancestor project root.
    roots <- root
    parent <- dirname(root)
    while (!identical(parent, roots[length(roots)])) {
        roots <- c(roots, parent)
        parent <- dirname(parent)
    }
    stages <- unlist(lapply(roots, list.files, pattern = "^\\.LEA-project-",
                            all.files = TRUE, full.names = TRUE), use.names = FALSE)
    for (stage in stages) {
        marker <- file.path(stage, "publication-pending")
        if (projectOccupied(marker)) {
            projectIdentity(stage)
            if (pathLink(marker) || !utils::file_test("-f", marker) ||
                file.access(marker, 4L) != 0L)
                stop("Unverifiable project recovery marker: ", marker)
            pending <- readLines(marker, warn = FALSE)
            if (!length(pending))
                stop("Unverifiable project recovery marker: ", marker)
            pending <- vapply(pending, function(line) {
                literal <- parse(text = line, keep.source = FALSE)
                if (length(literal) != 1L || !is.character(literal[[1L]]) ||
                    length(literal[[1L]]) != 1L || !absolutePath(literal[[1L]]))
                    stop("Unverifiable project recovery marker: ", marker)
                projectDestination(literal[[1L]])
            }, character(1))
            for (path in target)
                if (any(vapply(pending, projectDestinationsOverlap, logical(1),
                               second = projectDestination(path), root = dirname(stage))))
                    stop("Project publication or recovery is unresolved at: ", stage)
        }
    }
    invisible(NULL)
}

newProjectStage <- function(root)
{
    projectPath("check", root)
    stage <- new.env(parent = emptyenv())
    stage$path <- tempfile(".LEA-project-", tmpdir = root)
    stage$keep <- FALSE
    stage$converted <- FALSE
    if (!dir.create(stage$path, mode = "0700"))
        stop("Cannot acquire project preparation directory: ", stage$path)
    acquired <- FALSE
    on.exit(if (!acquired) {
        removed <- tryCatch({
            if (!is.null(stage$identity))
                projectPath("rmdir", stage$path, identity = stage$identity)
            !projectOccupied(stage$path)
        }, error = function(e) FALSE)
        if (!removed)
            message("Unverified preparation directory retained: ", stage$path)
    })
    stage$identity <- projectIdentity(stage$path)
    projectPath("private", stage$path)
    acquired <- TRUE
    stage
}

closeProjectStage <- function(stage)
{
    if (stage$keep)
        return(invisible(NULL))
    tryCatch({
        if (projectOccupied(stage$path)) {
            if (!identical(projectIdentity(stage$path), stage$identity))
                stop("Preparation directory identity has changed.")
            removeOwnedTree(stage$path)
        }
    }, error = function(e)
        message("Project preparation residue at ", stage$path, ": ", conditionMessage(e)))
    invisible(NULL)
}

# Remove only the enumerated regular files and empty directories of a verified
# acquired tree. The native rmdir operation refuses non-empty directories.
removeOwnedTree <- function(root)
{
    paths <- c(projectTree(root), root)
    directories <- dir.exists(paths)
    paths <- c(paths[!directories], paths[directories][order(nchar(paths[directories]),
                                                           decreasing = TRUE)])
    ids <- unname(vapply(paths, projectIdentity, character(1)))
    for (i in seq_along(paths))
        removeProjectMember(paths[i], ids[i])
    invisible(NULL)
}

removeProjectMember <- function(path, identity)
{
    if (!identical(projectIdentity(path), identity))
        stop("Project member identity changed: ", path)
    if (dir.exists(path))
        projectPath("rmdir", path, identity = identity)
    else if (!file.remove(path))
        stop("Cannot remove project file: ", path)
    if (projectOccupied(path))
        stop("Project member was not removed: ", path)
    invisible(NULL)
}

# No absolute, parent-relative or ambiguous internal references.
projectRelative <- function(path)
{
    if (!is.character(path) || anyNA(path) || any(!nzchar(path)) ||
        any(grepl("\\\\", path)) || any(grepl("^[/~]|^[A-Za-z]:", path)) ||
        any(grepl("(^|/)(\\.\\.?)(/|$)|//|/$", path)))
        stop("Invalid project-relative path.")
    path
}

projectLeaf <- function(path)
{
    if (length(path) != 1L || any(grepl("/", projectRelative(path), fixed = TRUE)))
        stop("Invalid project filename.")
    path
}

projectDirectory <- function(root, relative)
{
    relative <- projectRelative(relative)
    path <- root
    for (part in strsplit(relative, "/", fixed = TRUE)[[1L]]) {
        path <- file.path(path, part)
        if (!dir.exists(path) || pathLink(path))
            stop("Invalid project directory: ", path)
        projectIdentity(path)
        if (!identical(normalizePath(path, winslash = "/", mustWork = TRUE), path))
            stop("Project directory identity is ambiguous: ", path)
    }
    path
}

projectMember <- function(root, relative)
{
    relative <- projectRelative(relative)
    parent <- dirname(relative)
    if (parent != ".")
        projectDirectory(root, parent)
    path <- file.path(root, relative)
    if (pathLink(path) || !utils::file_test("-f", path) || file.access(path, 4L) != 0L)
        stop("Missing or invalid project member: ", path)
    projectIdentity(path)
    path
}

projectTree <- function(root)
{
    projectIdentity(root)
    if (!dir.exists(root) || file.access(root, 4L) != 0L ||
        (.Platform$OS.type != "windows" && file.access(root, 1L) != 0L))
        stop("Cannot enumerate project directory: ", root)
    paths <- list.files(root, all.files = TRUE, no.. = TRUE, full.names = TRUE)
    result <- paths
    for (path in paths) {
        projectIdentity(path)
        if (dir.exists(path))
            result <- c(result, projectTree(path))
        else if (!utils::file_test("-f", path))
            stop("Invalid project tree member: ", path)
    }
    result
}

projectShape <- function(path, geno = FALSE)
{
    if (!geno) {
        widths <- utils::count.fields(path, quote = "", comment.char = "",
                                      blank.lines.skip = FALSE)
        if (!length(widths) || anyNA(widths) || widths[1L] <= 0L ||
            any(widths != widths[1L]))
            stop("Incompatible or invalid input dimensions: ", path)
        return(c(length(widths), widths[1L]))
    }
    con <- file(path, "rt")
    on.exit(close(con))
    width <- n <- 0L
    repeat {
        lines <- readLines(con, n = 1024L, warn = FALSE)
        if (!length(lines))
            break
        widths <- nchar(lines, type = "bytes")
        if (!width)
            width <- widths[1L]
        if (!width || any(widths != width))
            stop("Incompatible or invalid input dimensions: ", path)
        n <- n + length(lines)
    }
    if (!n)
        stop("Incompatible or empty input: ", path)
    c(width, n)
}

checkProjectShape <- function(path, rows, columns)
{
    if (!identical(as.double(projectShape(path)), as.double(c(rows, columns))))
        stop("Invalid project result dimensions: ", path)
}

projectScalar <- function(x, minimum = 0)
    is.numeric(x) && length(x) == 1L && is.finite(x) && x >= minimum

projectFlag <- function(x)
    is.logical(x) && length(x) == 1L && !is.na(x)

# Validate the actual selected root before following any stored child reference.
# Relocation is used only for an already inspected private archive.
readProjectState <- function(file, type, relocate = FALSE, dimensions = TRUE)
{
    file <- pathArgument(file, "Project metadata", getwd())
    if (pathLink(file))
        stop("Invalid project metadata: ", file)
    file <- inputPath(file, "Project metadata", getwd(), paste0(type, "Project"))
    root <- dirname(file)
    kind <- paste0(type, "Project")
    proj <- readProjectData(file, kind)
    stored <- proj@projDir
    if (.Platform$OS.type == "windows" && is.character(stored))
        stored <- gsub("\\", "/", stored, fixed = TRUE)
    if (!is.character(stored) || length(stored) != 1L || is.na(stored) ||
        !absolutePath(stored) ||
        (!relocate && !identical(sub("/+$", "", stored), sub("/+$", "", root))))
        stop("Project metadata does not identify its owning directory: ", file)
    header <- projectLeaf(slot(proj, paste0(kind, ".file")))
    directory <- projectLeaf(sub("/$", "", slot(proj, paste0(type, "Dir"))))
    if (!identical(header, basename(file)) ||
        !identical(directory, paste0(basename(setExtension(file, "")), ".", type)))
        stop("Project names do not identify their owning directory: ", file)
    directory <- projectDirectory(root, directory)
    input <- projectLeaf(proj@input.file)
    if (getExtension(input) != if (type == "snmf") "geno" else "lfmm")
        stop("Invalid project input extension: ", file)
    name <- basename(setExtension(input, ""))
    if (type == "lfmm") {
        env <- proj@environment.file
        if (!is.character(env) || length(env) != 1L || is.na(env) || !nzchar(env) ||
            getExtension(basename(env)) != "env")
            stop("Invalid stored environmental reference.")
        if (!absolutePath(env))
            projectLeaf(env)
        name <- paste0(name, "_", basename(setExtension(env, "")))
    }
    if (!identical(header, paste0(name, ".", kind)))
        stop("Project metadata does not identify its input-derived name: ", file)
    if (!projectScalar(proj@n, 1) || !projectScalar(proj@L, 1))
        stop("Invalid stored project dimensions: ", file)
    proj@projDir <- paste0(root, if (endsWith(root, "/")) "" else "/")
    files <- character()
    optional <- character()
    dirs <- directory
    if (type == "pca") {
        if (!projectScalar(proj@K, 1) || proj@K > min(proj@n, proj@L) ||
            !projectFlag(proj@center) || !projectFlag(proj@scale))
            stop("Invalid PCA project dimensions or flags.")
        slots <- c("eigenvalue.file", "eigenvector.file", "sdev.file", "projection.file")
        leaves <- vapply(slots, function(name) projectLeaf(slot(proj, name)), character(1))
        stem <- basename(setExtension(proj@input.file, ""))
        if (!identical(unname(leaves), paste0(stem, c(".eigenvalues", ".eigenvectors",
                                                     ".sdev", ".projections"))))
            stop("Invalid PCA product references.")
        files <- vapply(leaves, function(leaf) projectMember(directory, leaf), character(1))
        if (dimensions)
            for (i in seq_along(files))
                checkProjectShape(files[i], proj@n, c(1L, proj@K, 1L, proj@K)[i])
        optional <- c(setExtension(files[1L], "tracywidom"),
                      setExtension(files[1L], ".tracywidom"))
    } else {
        if (length(proj@creationTime) != 1L || !is.finite(as.numeric(proj@creationTime)))
            stop("Invalid project creation time.")
        run.type <- paste0(type, "Class")
        refs <- slot(proj, paste0(run.type, ".files"))
        if (!is.character(refs) || !length(refs) || length(refs) != length(proj@K) ||
            anyNA(refs) || anyDuplicated(refs) || length(proj@runs) ||
            anyNA(proj@K) || any(proj@K < if (type == "lfmm") 0L else 1L))
            stop("Invalid stored run index: ", file)
        if (type == "lfmm") {
            if (!projectScalar(proj@D, 1) || length(proj@d) != length(refs) ||
                length(proj@all) != length(refs) || anyNA(proj@d) || anyNA(proj@all) ||
                any(proj@d < 1L | proj@d > proj@D))
                stop("Invalid LFMM covariate index.")
        }
        for (i in seq_along(refs)) {
            ref <- projectRelative(refs[i])
            if (!grepl(paste0("^K[0-9]+/run[0-9]+/[^/]+\\.", run.type, "$"), ref))
                stop("Invalid stored run path: ", ref)
            run.path <- projectMember(directory, ref)
            run <- readProjectData(run.path, run.type)
            if (!projectScalar(run@run, 1) || !projectScalar(run@K) ||
                run@K != proj@K[i] ||
                !identical(run@directory, paste0("K", run@K, "/run", run@run, "/")) ||
                !identical(paste0(run@directory, projectLeaf(slot(run, paste0(run.type, ".file")))), ref))
                stop("Run metadata does not match its stored path: ", run.path)
            run.dir <- dirname(run.path)
            files <- c(files, run.path)
            dirs <- c(dirs, dirname(run.dir), run.dir)
            stem <- basename(setExtension(run.path, ""))
            prefix <- paste0(basename(setExtension(proj@input.file, "")), "_r", run@run)
            if (type == "lfmm" && (!projectScalar(run@d, 1) || !projectFlag(run@all)))
                stop("Invalid LFMM run index: ", run.path)
            expected.stem <- if (type == "lfmm")
                paste0(prefix, if (run@all) "_a" else "_s", run@d, ".", run@K) else
                paste0(prefix, ".", run@K)
            if (!identical(stem, expected.stem))
                stop("Invalid project run name: ", run.path)
            if (type == "lfmm") {
                if (!projectScalar(run@d, 1) || !projectFlag(run@all) ||
                    run@d != proj@d[i] || run@all != proj@all[i] ||
                    !identical(projectLeaf(run@zscore.file), paste0(stem, ".zscore")))
                    stop("Invalid LFMM run references: ", run.path)
                score <- projectMember(run.dir, run@zscore.file)
                if (dimensions)
                    checkProjectShape(score, proj@L, 3L)
                files <- c(files, score)
                dic <- if (run@all) sub("_a[0-9]+(\\.[0-9]+)$", "_a\\1", stem) else stem
                optional <- c(optional, file.path(run.dir, paste0(dic, ".dic")))
            } else {
                if (!projectScalar(run@ploidy) || !projectFlag(run@entropy) ||
                    length(run@crossEntropy) != 1L ||
                    !identical(projectLeaf(run@Q.output.file), paste0(stem, ".Q")) ||
                    !identical(projectLeaf(run@G.output.file), paste0(stem, ".G")))
                    stop("Invalid sNMF run references: ", run.path)
                q <- projectMember(run.dir, run@Q.output.file)
                g <- projectMember(run.dir, run@G.output.file)
                if (dimensions) {
                    checkProjectShape(q, proj@n, run@K)
                    ploidy <- if (run@ploidy == 0L) 2L else run@ploidy
                    checkProjectShape(g, (as.double(ploidy) + 1) * proj@L, run@K)
                }
                files <- c(files, q, g)
            }
            proj@runs[[i]] <- run
        }
        if (type == "lfmm") {
            for (ref in unique(dirname(refs[proj@all]))) {
                inds <- which(dirname(refs) == ref)
                if (length(inds) != proj@D || !all(proj@all[inds]) ||
                    !setequal(proj@d[inds], seq_len(proj@D)))
                    stop("Incomplete joint LFMM run: ", ref)
            }
        } else {
            masked <- file.path(directory, "masked")
            if (projectOccupied(masked)) {
                projectDirectory(directory, "masked")
                dirs <- c(dirs, masked)
                optional <- file.path(masked, paste0(basename(setExtension(proj@input.file, "")), "_I.geno"))
            }
        }
    }
    optional <- unique(optional[projectOccupied(optional)])
    for (path in optional) {
        projectMember(dirname(path), basename(path))
        if (type == "snmf" && dimensions &&
            !identical(as.double(projectShape(path, TRUE)), as.double(c(proj@n, proj@L))))
            stop("Invalid published mask dimensions: ", path)
    }
    files <- c(unname(files), optional)
    identities <- vapply(c(file, files), projectIdentity, character(1))
    if (anyDuplicated(identities))
        stop("Aliased project members: ", file)
    list(project = proj, root = root, metadata = file, directory = directory,
         files = files, dirs = unique(dirs))
}

projectInputs <- function(state, type)
{
    extension <- if (type == "snmf") "geno" else "lfmm"
    inputs <- inputPath(state$project@input.file, "Stored input", state$root, extension)
    if (type == "lfmm")
        inputs <- c(inputs, inputPath(state$project@environment.file, "Stored environment",
                                      state$root, "env"))
    inputs
}

checkProjectInputDimensions <- function(state, type, inputs = projectInputs(state, type))
{
    proj <- state$project
    if (!identical(as.double(projectShape(inputs[1L], type == "snmf")),
                   as.double(c(proj@n, proj@L))) ||
        (type == "lfmm" &&
         !identical(as.double(projectShape(inputs[2L])), as.double(c(proj@n, proj@D)))))
        stop("Incompatible project input dimensions: ", state$metadata)
    invisible(inputs)
}

checkProjectOwnership <- function(state, type)
{
    actual <- projectTree(state$directory)
    if (length(setdiff(actual, c(state$dirs, state$files))))
        stop("Unrecognized members in project directory: ", state$directory)
    inputs <- projectInputs(state, type)
    if (any(startsWith(inputs, paste0(state$directory, "/"))) ||
        any(vapply(inputs, projectIdentity, character(1)) %in%
            vapply(c(state$metadata, state$files), projectIdentity, character(1))))
        stop("Project results alias a protected input.")
    invisible(state)
}

# Check before computing whether an existing target can safely be replaced.
checkProjectReplacement <- function(paths)
{
    for (path in paths)
        projectPath("check", path)
    invisible(NULL)
}

# Check all existing publication ancestors and their volume before calculation.
# Match old policies against short-lived members in the actual staging parents.
preflightProjectPublication <- function(stage, targets, prepared, directories = character())
{
    root <- dirname(stage$path)
    checkProjectPending(root, targets)
    volume <- sub(":.*$", "", stage$identity)
    parents <- unique(c(dirname(targets), directories[dir.exists(directories)]))
    checked <- character()
    for (parent in parents) {
        while (!parent %in% checked) {
            checkPathDirectory(parent, root)
            if (dir.exists(parent)) {
                projectPath("check", parent)
                if (sub(":.*$", "", projectIdentity(parent)) != volume)
                    stop("Project publication crosses filesystem volumes: ", parent)
            }
            checked <- c(checked, parent)
            if (identical(parent, root))
                break
            parent <- dirname(parent)
        }
    }
    present <- projectOccupied(targets)
    probe.keys <- paste(dirname(prepared), targets %in% directories)
    selected <- which(present | !duplicated(probe.keys))
    for (i in selected) {
        path <- prepared[i]
        createProjectDirectory(dirname(path))
        projectPath("check", dirname(path))
        probe <- tempfile("policy-", tmpdir = dirname(path))
        directory <- targets[i] %in% directories
        acquired <- if (directory) dir.create(probe) else file.create(probe)
        if (!acquired)
            stop("Cannot prepare project access policy probe: ", probe)
        identity <- projectIdentity(probe)
        tryCatch({
            projectPath("policy", probe)
            if (present[i])
                projectPath("protect", targets[i], probe)
        }, finally = removeProjectMember(probe, identity))
    }
    invisible(NULL)
}

preflightAnalysisPublication <- function(stage, paths, input, runs, mask = NULL)
{
    tree <- file.path(stage$path, basename(paths$directory))
    targets <- c(paths$metadata, input$outputs, paths$directory)
    prepared <- c(file.path(stage$path, basename(paths$metadata)),
                  if (length(input$outputs))
                      file.path(stage$path, "converted", basename(input$outputs)), tree)
    directories <- paths$directory
    for (run in runs) {
        targets <- c(targets, dirname(run$final), run$final,
                     file.path(run$final, basename(run$files)))
        prepared <- c(prepared, dirname(run$directory), run$directory, run$files)
        directories <- c(directories, dirname(run$final), run$final)
    }
    if (!is.null(mask)) {
        targets <- c(targets, dirname(mask), mask)
        prepared <- c(prepared, file.path(tree, "masked"),
                      file.path(if (paths$replace) file.path(tree, "masked") else
                          file.path(stage$path, "publish-mask"), basename(mask)))
        directories <- c(directories, dirname(mask))
    }
    checkProjectPending(paths$root, targets)
    # Existing continuation ancestors are checked as parents, not replacements.
    keep <- !duplicated(targets)
    if (!paths$replace)
        keep <- keep & !(targets %in% directories & projectOccupied(targets))
    preflightProjectPublication(stage, targets[keep], prepared[keep], directories)
}

stageProjectHeader <- function(stage, proj, type)
{
    if (type != "pca")
        proj@runs <- list()
    path <- file.path(stage$path, slot(proj, paste0(type, "Project.file")))
    writeProjectData(proj, path)
    if (!identical(readProjectData(path, paste0(type, "Project")), proj))
        stop("Cannot verify prepared project metadata: ", path)
    path
}

# The selected targets are either absent or explicitly authorized old members.
# Each successful move is registered before another operation can interrupt it.
publishProject <- function(stage, from, to, replace = character(), verify = function() NULL,
                           old.members = character())
{
    if (length(from) != length(to) || anyDuplicated(to) || anyDuplicated(from))
        stop("Invalid project publication plan.")
    checkProjectPending(dirname(stage$path), to)
    existing <- projectOccupied(to)
    if (any(existing & !(to %in% replace)))
        stop("Destination already exists and cannot be safely replaced: ",
             to[which(existing & !(to %in% replace))[1L]])
    old <- to[existing]
    if (anyDuplicated(vapply(c(from, old), projectIdentity, character(1))))
        stop("Aliased project publication members.")
    checkProjectReplacement(old)
    old.trees <- vector("list", length(old))
    for (i in which(existing)) {
        if (dir.exists(to[i])) {
            before <- projectTree(to[i])
            if (!setequal(before, old.members))
                stop("Existing project tree differs from its verified inventory.")
            old.trees[[match(to[i], old)]] <- stats::setNames(vapply(before, projectIdentity, character(1)),
                                                       substring(before, nchar(to[i]) + 2L))
            after <- projectTree(from[i])
            checkProjectReplacement(before)
            for (member in after)
                projectPath("policy", member)
            for (path in before) {
                relative <- substring(path, nchar(to[i]) + 2L)
                prepared <- file.path(from[i], relative)
                if (projectOccupied(prepared))
                    projectPath("protect", path, prepared)
            }
        }
        projectPath("protect", to[i], from[i])
    }
    for (path in from) {
        projectPath("policy", path)
        if (dir.exists(path))
            for (member in projectTree(path))
                projectPath("policy", member)
    }
    original <- unname(vapply(from, projectIdentity, character(1)))
    old.ids <- unname(vapply(old, projectIdentity, character(1)))
    backup <- tempfile("backup-", tmpdir = stage$path)
    if (!dir.create(backup, mode = "0700"))
        stop("Cannot acquire project recovery directory.")
    projectPath("private", backup)
    saved <- file.path(backup, seq_along(old))
    attempted.old <- rep(FALSE, length(old))
    attempted.new <- rep(FALSE, length(from))
    parents <- character()
    parent.ids <- character()
    done <- FALSE
    keep.before <- stage$keep
    marker <- file.path(stage$path, "publication-pending")
    checkNewPaths(marker)
    writeLines(encodeString(to, quote = '"'), marker)
    move <- function(source, target, identity)
        projectPath("move", source, target, identity)
    on.exit({
        if (!done) {
            suspendInterrupts({
                stage$keep <- TRUE
                failures <- character()
                restore <- function(source, target, identity) {
                    tryCatch({
                        # The intent precedes the syscall. Inspect the attained
                        # state even if the operation itself reported failure.
                        if (projectOccupied(source) &&
                            identical(projectIdentity(source), identity) &&
                            !projectOccupied(target))
                            move(source, target, identity)
                        else if (!(projectOccupied(target) &&
                                   identical(projectIdentity(target), identity) &&
                                   !projectOccupied(source)))
                            stop("Unresolved project move: ", source, " / ", target)
                    }, error = function(e) failures <<- c(failures, conditionMessage(e)))
                }
                for (i in rev(which(attempted.new)))
                    restore(to[i], from[i], original[i])
                for (i in rev(which(attempted.old)))
                    restore(saved[i], old[i], old.ids[i])
                for (i in rev(seq_along(parents))) {
                    path <- parents[i]
                    tryCatch(removeProjectMember(path, parent.ids[i]), error = function(e)
                        failures <<- c(failures, conditionMessage(e)))
                }
                for (i in which(attempted.old))
                    if (!identical(tryCatch(projectIdentity(old[i]), error = function(e) NULL),
                                   old.ids[i]))
                        failures <- c(failures, paste("Unverified restored member", old[i]))
                for (i in which(attempted.new))
                    if (!identical(tryCatch(projectIdentity(from[i]), error = function(e) NULL),
                                   original[i]))
                        failures <- c(failures, paste("Unverified returned preparation", from[i]))
                for (i in which(attempted.old)) {
                    tree <- old.trees[[i]]
                    tryCatch({
                        if (!is.null(tree)) {
                            restored <- file.path(old[i], names(tree))
                            if (!setequal(projectTree(old[i]), restored) ||
                                !identical(unname(vapply(restored, projectIdentity, character(1))),
                                           unname(tree)))
                                stop("Unverified restored project tree: ", old[i])
                        }
                        kind <- getExtension(old[i])
                        if (kind %in% c("lfmmProject", "snmfProject", "pcaProject"))
                            readProjectState(old[i], sub("Project$", "", kind), dimensions = FALSE)
                    }, error = function(e) failures <<- c(failures, conditionMessage(e)))
                }
                if (length(failures)) {
                    stage$keep <- TRUE
                    message("Project restoration unresolved; recovery retained at ", stage$path,
                            ": ", paste(failures, collapse = "; "))
                } else {
                    if (file.remove(marker))
                        stage$keep <- keep.before
                    else
                        message("Restored project; recovery marker retained at ", stage$path)
                }
            })
        }
    }, add = TRUE)
    # Keep recovery material until rollback or committed cleanup is complete.
    stage$keep <- TRUE
    suspendInterrupts({
        # Move the old metadata first (it is the last publication target).
        for (i in rev(seq_along(old))) {
            attempted.old[i] <- TRUE
            move(old[i], saved[i], old.ids[i])
        }
        for (i in seq_along(to)) {
            missing <- character()
            parent <- dirname(to[i])
            while (!dir.exists(parent)) {
                if (projectOccupied(parent) || identical(parent, dirname(parent)))
                    stop("Invalid project publication parent: ", parent)
                missing <- c(parent, missing)
                parent <- dirname(parent)
            }
            for (path in missing) {
                if (!dir.create(path))
                    stop("Cannot acquire project publication parent: ", path)
                parents <- c(parents, path)
                parent.ids <- c(parent.ids, projectIdentity(path))
            }
            projectPath("check", dirname(to[i]))
            attempted.new[i] <- TRUE
            move(from[i], to[i], original[i])
            if (!identical(projectIdentity(to[i]), original[i]))
                stop("Published member identity changed: ", to[i])
            j <- match(to[i], old)
            if (!is.na(j)) {
                projectPath("match", saved[j], to[i])
                for (relative in names(old.trees[[j]])) {
                    prepared <- file.path(to[i], relative)
                    if (projectOccupied(prepared))
                        projectPath("match", file.path(saved[j], relative), prepared)
                }
            }
        }
        verified <- verify()
    })
    # Leaving suspendInterrupts need not deliver a pending SIGINT. Give R
    # an explicit interrupt check while the verified moves are reversible.
    base::Sys.sleep(0)
    done <- TRUE
    marker.removed <- file.remove(marker)
    if (!marker.removed) {
        message("Published project; recovery marker retained at ", stage$path)
    }
    tryCatch({
        for (i in seq_along(saved)) {
            tree <- old.trees[[i]]
            if (!is.null(tree)) {
                mapped <- file.path(saved[i], names(tree))
                if (!setequal(projectTree(saved[i]), mapped))
                    stop("Recovery tree no longer matches the verified old inventory.")
                directories <- dir.exists(mapped)
                order <- c(which(!directories), which(directories)[order(
                    nchar(mapped[directories]), decreasing = TRUE)])
                for (j in order)
                    removeProjectMember(mapped[j], unname(tree[j]))
            }
            removeProjectMember(saved[i], old.ids[i])
        }
        removeProjectMember(backup, projectIdentity(backup))
        if (marker.removed)
            stage$keep <- keep.before
    }, error = function(e) {
        stage$keep <- TRUE
        message("Published project; recovery residue retained at ", stage$path,
                ": ", conditionMessage(e))
    })
    invisible(verified)
}

stageAnalysisRuns <- function(runs, paths, stage)
{
    for (i in seq_along(runs)) {
        run <- runs[[i]]
        run$final <- run$directory
        run$directory <- file.path(stage$path, basename(paths$directory),
                                   basename(dirname(run$directory)), basename(run$directory))
        run$prefix <- file.path(run$directory, basename(run$prefix))
        run$files <- file.path(run$directory, basename(run$files))
        run$native <- if (is(paths$project, "lfmmProject")) nativePath(run$prefix) else
            nativePath(run$files[1:2])
        runs[[i]] <- run
    }
    validatePlannedPaths(unlist(lapply(runs, `[[`, "files"), use.names = FALSE))
    runs
}

stageConversions <- function(stage, input)
{
    if (stage$converted || !length(input$outputs))
        return(character())
    from <- file.path(stage$path, basename(input$outputs))
    copy <- file.path(stage$path, "converted")
    createProjectDirectory(copy)
    target <- file.path(copy, basename(from))
    projectCopy(from, target)
    target
}

publishAnalysis <- function(stage, paths, proj, type, input, run = NULL, mask = NULL)
{
    if (paths$replace && !is.null(run))
        return(invisible(NULL))
    header <- stageProjectHeader(stage, proj, type)
    conversions <- stageConversions(stage, input)
    targets <- if (length(conversions)) input$outputs else character()
    from <- conversions
    replace <- character()
    if (is.null(run)) {
        from <- c(from, file.path(stage$path, basename(paths$directory)))
        targets <- c(targets, paths$directory)
        if (paths$replace)
            replace <- paths$directory
    } else {
        from <- c(from, run$directory)
        targets <- c(targets, run$final)
    }
    if (!is.null(mask)) {
        from <- c(from, mask)
        target.mask <- file.path(paths$directory, "masked", basename(mask))
        targets <- c(targets, target.mask)
        if (projectOccupied(target.mask))
            replace <- c(replace, target.mask)
    }
    if (projectOccupied(paths$metadata))
        replace <- c(replace, paths$metadata)
    publishProject(stage, c(from, header), c(targets, paths$metadata), replace,
                   function() readProjectState(paths$metadata, type, dimensions = FALSE),
                   if (paths$replace) paths$old.members else character())
    stage$converted <- TRUE
    showProjectPath(paths$metadata, type)
    invisible(NULL)
}

checkPreparedLfmm <- function(run, proj, d, k, all, dims, env.dims)
{
    if (!identical(as.double(c(proj@n, proj@L, proj@D)),
                   as.double(c(dims, env.dims[2L]))))
        stop("Invalid LFMM returned dimensions.")
    tag <- paste0(run$prefix, if (all) "_a" else "_s", d, ".", k)
    dic <- if (all) paste0(run$prefix, "_a.", k, ".dic") else paste0(tag, ".dic")
    for (path in c(dic, paste0(tag, ".lfmmClass"), paste0(tag, ".zscore")))
        projectMember(run$directory, basename(path))
    for (path in paste0(tag, ".zscore"))
        checkProjectShape(path, proj@L, 3L)
}

removeProjectState <- function(file, type)
{
    state <- readProjectState(file, type)
    checkProjectPending(state$root, c(state$metadata, state$directory))
    checkProjectOwnership(state, type)
    paths <- c(state$files, state$dirs[order(nchar(state$dirs), decreasing = TRUE)],
               state$metadata)
    checkProjectReplacement(paths)
    identities <- unname(vapply(paths, projectIdentity, character(1)))
    removed <- rep(FALSE, length(paths))
    complete <- FALSE
    on.exit(if (!complete)
        try(message("Project removal incomplete; removed: ", paste(paths[removed], collapse = ", "),
                    "; remaining: ", paste(paths[!removed], collapse = ", ")), silent = TRUE))
    for (i in seq_along(paths)) {
        suspendInterrupts({
            removeProjectMember(paths[i], identities[i])
            removed[i] <- TRUE
        })
    }
    complete <- TRUE
    invisible(TRUE)
}

sameProjectBytes <- function(first, second)
{
    size <- file.info(c(first, second))$size
    if (anyNA(size) || size[1L] != size[2L])
        return(FALSE)
    a <- file(first, "rb")
    on.exit(close(a), add = TRUE)
    b <- file(second, "rb")
    on.exit(close(b), add = TRUE)
    remaining <- size[1L]
    while (remaining > 0) {
        count <- as.integer(min(remaining, 65536))
        x <- readBin(a, "raw", n = count)
        y <- readBin(b, "raw", n = count)
        if (length(x) != count || !identical(x, y))
            return(FALSE)
        remaining <- remaining - count
    }
    !length(readBin(a, "raw", n = 1L)) && !length(readBin(b, "raw", n = 1L))
}

sameProjectFiles <- function(source, target)
    length(source) == length(target) &&
        all(vapply(seq_along(source), function(i) sameProjectBytes(source[i], target[i]), logical(1)))

projectCopy <- function(source, target)
{
    if (!all(file.copy(source, target)) || !sameProjectFiles(source, target))
        stop("Cannot verify prepared project copy.")
}

combineProjectRuns <- function(combined.file, file.to.combine, combined, to.combine, type)
{
    state <- readProjectState(combined.file, type, dimensions = FALSE)
    source <- readProjectState(file.to.combine, type, dimensions = FALSE)
    checkProjectPending(source$root, c(source$metadata, source$directory))
    checkProjectPending(state$root, c(state$metadata, state$directory))
    checkProjectOwnership(state, type)
    checkProjectReplacement(state$metadata)
    stage <- NULL
    on.exit(if (!is.null(stage)) closeProjectStage(stage), add = TRUE)
    suspendInterrupts(stage <- newProjectStage(state$root))
    targets <- prepared <- character()
    stem <- basename(setExtension(combined@input.file, ""))
    original.count <- length(combined@K)
    for (run in to.combine@runs) {
        k <- run@K
        number <- if (type == "lfmm") original.count + run@run else
            sum(combined@K == k) + 1L
        folder <- paste0("K", k, "/run", number, "/")
        target <- file.path(state$directory, sub("/$", "", folder))
        directory <- file.path(stage$path, basename(state$directory), sub("/$", "", folder))
        if (!target %in% targets) {
            checkPathDirectory(target, state$root)
            checkNewPaths(target)
            createProjectDirectory(directory)
            targets <- c(targets, target)
            prepared <- c(prepared, directory)
        }
        old.folder <- file.path(source$directory, run@directory)
        prefix <- paste0(stem, "_r", number)
        if (type == "lfmm") {
            prefix <- paste0(prefix, if (run@all) "_a" else "_s", run@d, ".", k)
            score <- paste0(prefix, ".zscore")
            projectCopy(file.path(old.folder, run@zscore.file), file.path(directory, score))
            old.dic <- if (run@all)
                sub("_a[0-9]+(\\.[0-9]+)\\.zscore$", "_a\\1.dic", run@zscore.file) else
                basename(setExtension(run@zscore.file, ".dic"))
            new.dic <- if (run@all)
                paste0(stem, "_r", number, "_a.", k, ".dic") else paste0(prefix, ".dic")
            if (projectOccupied(file.path(old.folder, old.dic)) &&
                !projectOccupied(file.path(directory, new.dic)))
                projectCopy(file.path(old.folder, old.dic), file.path(directory, new.dic))
            run@zscore.file <- score
            run@lfmmClass.file <- paste0(prefix, ".lfmmClass")
        } else {
            prefix <- paste0(prefix, ".", k)
            q <- paste0(prefix, ".Q")
            g <- paste0(prefix, ".G")
            projectCopy(file.path(old.folder, run@Q.output.file), file.path(directory, q))
            projectCopy(file.path(old.folder, run@G.output.file), file.path(directory, g))
            run@Q.output.file <- q
            run@G.output.file <- g
            run@snmfClass.file <- paste0(prefix, ".snmfClass")
        }
        run@directory <- folder
        run@run <- as.integer(number)
        if (type == "lfmm") {
            save.lfmmClass(run, file.path(directory, run@lfmmClass.file))
            combined <- addRun.lfmmProject(combined, run)
        } else {
            save.snmfClass(run, file.path(directory, run@snmfClass.file))
            combined <- addRun.snmfProject(combined, run)
        }
    }
    header <- stageProjectHeader(stage, combined, type)
    publishProject(stage, c(prepared, header), c(targets, state$metadata), state$metadata,
                   function() readProjectState(state$metadata, type, dimensions = FALSE))
    showProjectPath(state$metadata, type)
    state$metadata
}

saveProjectRecord <- function(object, file, type)
{
    state <- readProjectState(file, type)
    checkProjectPending(state$root, c(state$metadata, state$directory))
    # Runs already published by the fitting/combination paths are immutable.
    # This internal saver may update a validated header, not introduce children.
    if (!identical(object@projDir, state$project@projDir) ||
        !identical(slot(object, paste0(type, "Project.file")), basename(state$metadata)) ||
        !identical(slot(object, paste0(type, "Dir")), slot(state$project, paste0(type, "Dir"))) ||
        (type != "pca" && !identical(object@runs, state$project@runs)))
        stop("Project metadata must be saved with its verified owning project.")
    checkProjectOwnership(state, type)
    checkProjectReplacement(state$metadata)
    stage <- NULL
    on.exit(if (!is.null(stage)) closeProjectStage(stage), add = TRUE)
    suspendInterrupts(stage <- newProjectStage(state$root))
    header <- stageProjectHeader(stage, object, type)
    publishProject(stage, header, state$metadata, state$metadata,
                   function() readProjectState(state$metadata, type))
    showProjectPath(state$metadata, type)
    state$metadata
}
