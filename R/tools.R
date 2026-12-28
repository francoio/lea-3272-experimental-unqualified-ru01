
start.silent <- function (silent, d, extension)
{
    if (silent) { 
        log = paste(d, extension, ".log", sep="")
        sink(log)
    }
}

stop.silent <- function(silent)
{
    if (silent)
        sink()
}

modified <- function(file1, file2)
{
    if (! file.exists(file2) || !file.exists(file1)) {
        return(TRUE)        
    } else {
        return (file.info(file1)$mtime > file.info(file2)$mtime)
    }
}

getExtension <- function(file)
{
    l = strsplit(file, "\\.")[[1]]
    return(l[length(l)])
}

setExtension <- function(file, ext)
{
    out = dirname(file)
    l = strsplit(basename(file), "\\.")[[1]]
    if (length(l) >= 2) {
        out = paste(out, l[1], sep="/")
        if (length(l) >= 3) {
            for (i in 2:(length(l)-1)) 
                out = paste(out, l[i], sep=".")
            }
            out = paste(out, ext, sep="")
        } else if (length(l) == 1) {
            out = paste(out, l[1], sep="/")
            out = paste(out, ext, sep="")
        } else {
        out = NULL
    }

    return(out)     
}

absolutePath <- function(path)
{
    if (.Platform$OS.type == "windows")
        grepl("^([A-Za-z]:[/\\\\]|[/\\\\]{2})", path)
    else
        startsWith(path, "/")
}

pathArgument <- function(path, argument, base)
{
    if (!is.character(path) || length(path) != 1L || is.na(path) ||
        !nzchar(path) || Encoding(path) == "bytes")
        stop(argument, " must be one non-missing, non-empty file path.")
    path <- path.expand(path)
    if (absolutePath(path))
        return(path)
    if (.Platform$OS.type == "windows" && grepl("^([A-Za-z]:|[/\\\\])", path))
        stop(argument, " uses an ambiguous drive-relative path: ", path)
    file.path(base, path)
}

inputPath <- function(path, argument, base, extensions)
{
    original <- path
    path <- pathArgument(path, argument, base)
    if (!utils::file_test("-f", path) || file.access(path, 4L) != 0L)
        stop(argument, " is not a readable regular file: ", original)
    effective <- normalizePath(path, winslash = "/", mustWork = TRUE)
    accepted <- function(name)
        any(endsWith(basename(name), paste0(".", extensions)))
    if (!accepted(path) || !accepted(effective))
        stop(argument, " must have an accepted extension (",
             paste(extensions, collapse = ", "), "): ", original)
    effective
}

pathLink <- function(path)
{
    link <- Sys.readlink(path)
    !is.na(link) & nzchar(link)
}

# Generated destinations are rooted at a canonical input parent.
# Missing descendants are permitted only for documented internal directories.
checkPathDirectory <- function(path, root)
{
    if (identical(path, root)) {
        if (!dir.exists(root) || file.access(root, 3L) != 0L)
            stop("Project parent is not writable: ", root)
        return(invisible(path))
    }
    parent <- dirname(path)
    if (identical(path, parent))
        stop("Invalid project directory: ", path)
    checkPathDirectory(parent, root)
    if (any(pathLink(path)) ||
        (file.exists(path) && !dir.exists(path)) ||
        (dir.exists(path) &&
            (!identical(normalizePath(path, winslash = "/", mustWork = TRUE), path) ||
             file.access(path, 3L) != 0L)))
        stop("Invalid project directory: ", path)
    if (!dir.exists(path) && dir.exists(parent) && file.access(parent, 3L) != 0L)
        stop("Project parent is not writable: ", parent)
    invisible(path)
}

checkNewPaths <- function(paths)
{
    occupied <- file.exists(paths) | pathLink(paths)
    if (any(occupied))
        stop("Destination already exists and cannot be safely replaced: ",
             paths[which(occupied)[1L]])
    if (anyDuplicated(paths))
        stop("Conflicting output paths: ", paths[anyDuplicated(paths)])
    invisible(paths)
}

createProjectDirectory <- function(path)
{
    if (!dir.exists(path) && !dir.create(path, recursive = TRUE))
        stop("Cannot create project directory: ", path)
}

nativePath <- function(path)
{
    if (!length(path) || anyNA(path) || any(Encoding(path) == "bytes"))
        stop("File path cannot be represented in the native encoding.")
    native <- iconv(enc2utf8(path), from = "UTF-8", to = "")
    # enc2native can substitute text for code points outside the current locale.
    native <- enc2native(native)
    if (anyNA(native) || any(enc2utf8(native) != enc2utf8(path)))
        stop("File path cannot be represented in the native encoding: ",
             path[which(is.na(native) | enc2utf8(native) != enc2utf8(path))[1L]])
    if (.Platform$OS.type == "windows") {
        wide <- iconv(native, from = "", to = "UTF-16LE", toRaw = TRUE)
        if (any(lengths(wide) == 0L & nzchar(native)))
            stop("File path cannot be represented in UTF-16.")
        if (any(lengths(wide) / 2 >= 32768))
            stop("File path exceeds Windows path capacity.")
    }
    native
}

validatePlannedPaths <- function(paths)
    .Call(R_lea_validate_planned_paths, nativePath(paths))

skipExistingConversion <- function(input, output)
{
    if (!file.exists(input) || !(file.exists(output) || pathLink(output)))
        return(FALSE)
    validatePlannedPaths(path.expand(output))
}

# Match the GENO bridge's two auxiliary names for a generated .geno target.
vcfOutputs <- function(geno)
    c(geno, setExtension(geno, ".vcfsnp"), setExtension(geno, ".removed"))

# Resolve the spelling passed to native code without changing returned names.
dispatchPath <- function(path)
    pathArgument(path, "File path", getwd())

preflightExternalPaths <- function(outputs, protected)
{
    outputs <- vapply(outputs, dispatchPath, character(1), USE.NAMES = FALSE)
    if (any(!dir.exists(dirname(outputs))))
        stop("Invalid output parent: ", outputs[which(!dir.exists(dirname(outputs)))[1L]])
    validatePlannedPaths(outputs)
    for (input in protected) {
        resolved <- normalizePath(dispatchPath(input), winslash = "/", mustWork = TRUE)
        if (!validatePlannedPaths(c(resolved, outputs))[1L])
            stop("Input does not identify a regular file: ", input)
    }
    invisible(NULL)
}

# Match test_input_file's force-disabled reuse and source-derived names.
legacyConversionPlan <- function(source, format = "geno")
{
    from <- getExtension(basename(source))
    if (!(from %in% c("geno", "lfmm", "vcf", "ancestrymap", "ped")))
        stop("Unsupported genotype extension: ", from)
    if (from == format)
        return(list(target = source, outputs = character()))
    if (from == "vcf") {
        geno <- setExtension(source, ".geno")
        if (skipExistingConversion(source, geno))
            return(list(target = geno, outputs = character()))
        if (format == "geno")
            return(list(target = geno, outputs = vcfOutputs(geno)))
        lfmm <- setExtension(geno, ".lfmm")
        return(list(target = lfmm, outputs = c(vcfOutputs(geno), lfmm)))
    }
    target <- setExtension(source, paste0(".", format))
    list(target = target,
         outputs = if (skipExistingConversion(source, target)) character() else target)
}

analysisInput <- function(path, base, extension)
{
    source <- inputPath(path, "input.file", base,
                        c("geno", "lfmm", "vcf", "ancestrymap", "ped"))
    from <- getExtension(basename(source))
    if (identical(basename(source), paste0(".", from)))
        stop("input.file must have a filename stem: ", path)
    target <- if (from == extension) source else
        setExtension(source, paste0(".", extension))
    outputs <- character()
    if (from != extension && !file.exists(target)) {
        outputs <- target
        if (from == "vcf") {
            geno <- setExtension(source, ".geno")
            outputs <- unique(c(outputs, vcfOutputs(geno)))
        }
        checkNewPaths(outputs)
        if (file.access(dirname(target), 3L) != 0L)
            stop("Conversion parent is not writable: ", dirname(target))
    } else if (from != extension) {
        # Existing conversions have historically been reused without writing.
        resolved <- inputPath(target, "Converted input", base, extension)
        if (!identical(resolved, target))
            stop("Converted input refers to a different file: ", target)
    }
    nativePath(c(source, outputs))
    list(source = source, target = target, outputs = outputs, from = from)
}

convertAnalysisInput <- function(input, stage)
{
    if (!length(input$outputs))
        return(input$target)
    target <- file.path(stage$path, basename(input$target))
    source <- nativePath(input$source)
    validatePlannedPaths(c(input$source, file.path(stage$path, basename(input$outputs))))
    if (input$from == "vcf") {
        geno <- file.path(stage$path, basename(setExtension(input$source, ".geno")))
        vcf2geno(source, nativePath(geno))
        if (getExtension(target) == "lfmm") {
            if (file.info(geno)$size == 0)
                stop("VCF conversion produced no retained loci.")
            geno2lfmm(nativePath(geno), nativePath(target))
        }
    } else {
        converter <- get(paste0(input$from, "2", getExtension(target)),
                         envir = environment(convertAnalysisInput), inherits = FALSE)
        converter(source, nativePath(target))
    }
    for (path in file.path(stage$path, basename(input$outputs)))
        projectMember(stage$path, basename(path))
    target
}

# Preserve exact finite double values in the historical R expression format.
# Retain the default dput options for types, names and attributes.
writeProjectData <- function(object, path)
{
    dput(object, path, control = c("keepNA", "keepInteger", "niceNames",
                                  "showAttributes", "hexNumeric"))
}

# Read the literal dput representation emitted by LEA project writers.
# Parsed calls are decoded individually; the metadata is never evaluated.
readProjectData <- function(path, type)
{
    invalid <- function()
        stop("Unsupported project metadata: ", path)
    if (!utils::file_test("-f", path) || pathLink(path))
        invalid()
    budget <- file.info(path)$size
    if (!is.finite(budget) || budget <= 0)
        invalid()
    decode <- function(value) {
        budget <<- budget - 1
        if (budget < 0)
            invalid()
        if (is.null(value) || is.atomic(value))
            return(value)
        if (!is.call(value) || !is.symbol(value[[1L]]))
            invalid()
        args <- as.list(value)[-1L]
        op <- as.character(value[[1L]])
        if (op == "structure" && identical(names(args), c("", "class")) &&
            identical(decode(args[[2L]]), c("POSIXct", "POSIXt"))) {
            time <- decode(args[[1L]])
            if (!is.numeric(time) || length(time) != 1L || !is.finite(time))
                invalid()
            return(structure(time, class = c("POSIXct", "POSIXt")))
        }
        if (!is.null(names(args)))
            invalid()
        args <- lapply(args, decode)
        if (op == "c" && all(vapply(args, is.atomic, logical(1L))))
            return(unlist(args, use.names = FALSE))
        if (op %in% c("character", "integer", "numeric", "logical", "list") &&
            (!length(args) || identical(args, list(0))))
            return(switch(op, character = character(), integer = integer(),
                          numeric = numeric(), logical = logical(), list = list()))
        if (op %in% c("-", ":") &&
            length(args) == (if (op == "-") 1L else 2L)) {
            if (!all(vapply(args, function(x) is.numeric(x) && length(x) == 1L &&
                            is.finite(x), logical(1L))))
                invalid()
            if (op == "-")
                return(-args[[1L]])
            count <- abs(args[[1L]] - args[[2L]]) + 1
            if (is.finite(count) && count <= budget) {
                budget <<- budget - count
                return(args[[1L]]:args[[2L]])
            }
        }
        invalid()
    }

    expr <- parse(path, keep.source = FALSE)
    if (length(expr) != 1L || !is.call(expr[[1L]]))
        invalid()
    fields <- as.list(expr[[1L]])
    if (length(fields) < 3L || !identical(fields[[1L]], quote(new)) ||
        !identical(fields[[2L]], type))
        invalid()
    fields <- fields[-c(1L, 2L)]
    if (is.null(names(fields)) || anyDuplicated(names(fields)) ||
        !setequal(names(fields), names(getSlots(type))))
        invalid()
    do.call(new, c(list(type), lapply(fields, decode)))
}

projectPaths <- function(input, type, project, environment = NULL)
{
    root <- dirname(input)
    stem <- basename(setExtension(input, ""))
    suffix <- ""
    if (!is.null(environment)) {
        if (basename(environment) == ".env")
            stop("environment.file must have a filename stem: ", environment)
        suffix <- paste0("_", basename(setExtension(environment, "")))
    }
    name <- paste0(stem, suffix)
    kind <- paste0(type, "Project")
    leaf <- paste0(name, ".", kind)
    directory <- paste0(name, ".", type)
    metadata <- file.path(root, leaf)
    output <- file.path(root, directory)
    checkProjectPending(root, c(metadata, output))
    directory.slot <- paste0(type, "Dir")
    checkPathDirectory(output, root)
    existing <- file.exists(metadata)
    if (type == "lfmm" && !existing && grepl(".", name, fixed = TRUE)) {
        legacy <- file.path(root, paste0(sub("\\.[^.]*$", "", name),
                                         c(".lfmmProject", ".lfmm")))
        if (any(file.exists(legacy) | pathLink(legacy)))
            stop("Cannot establish identity of legacy LFMM project paths: ", legacy[1L])
    }
    if (pathLink(metadata) || dir.exists(metadata))
        stop("Invalid project metadata destination: ", metadata)

    replace <- existing && identical(project, "new")
    prior <- NULL
    old.members <- character()
    if (existing) {
        state <- readProjectState(metadata, type)
        prior <- state$project
        checkProjectOwnership(state, type)
        stored <- projectInputs(state, type)
        supplied <- c(input, environment)
        if (!file.exists(input) ||
            !identical(projectIdentity(stored[1L]), projectIdentity(input)))
            stop("Project has a different input file: ", metadata)
        if (!is.null(environment) &&
            !identical(projectIdentity(stored[2L]), projectIdentity(environment)))
            stop("Project has a different environment file: ", metadata)
        if (file.access(metadata, 2L) != 0L)
            stop("Project metadata is not writable: ", metadata)
        checkProjectReplacement(metadata)
        if (replace) {
            checkProjectReplacement(c(state$dirs, state$files))
            old.members <- setdiff(c(state$dirs, state$files), state$directory)
        }
        if (!replace) {
            dims <- projectShape(input, type == "snmf")
            if (!identical(as.double(dims), as.double(c(prior@n, prior@L))) ||
                (type == "lfmm" &&
                 !identical(as.double(projectShape(environment)),
                            as.double(c(prior@n, prior@D)))))
                stop("Incompatible project input dimensions: ", metadata)
            changed <- any(prior@creationTime < file.info(supplied)$mtime)
            if (changed && !identical(project, "force"))
                stop("Project input has been modified since creation: ", metadata)
            if (identical(project, "force"))
                warning("Continuing the same compatible project inputs with project = 'force': ",
                        metadata)
        }
    } else {
        checkNewPaths(c(metadata, output))
    }
    if (!existing || replace) {
        proj <- new(kind)
        proj@projDir <- paste0(root, if (endsWith(root, "/")) "" else "/")
        proj@input.file <- basename(input)
        slot(proj, paste0(kind, ".file")) <- leaf
        slot(proj, directory.slot) <- paste0(directory, "/")
        proj@creationTime <- Sys.time()
        if (!is.null(environment))
            proj@environment.file <- if (dirname(environment) == root)
                basename(environment) else environment
    } else {
        proj <- prior
    }
    list(project = proj, root = root, directory = output, metadata = metadata,
         stem = stem, existing = existing, replace = replace, old.members = old.members)
}

analysisRuns <- function(paths, K, repetitions, increment = 1L, indices = list(NULL),
                         all = FALSE)
{
    runs <- list()
    prior <- paths$project@K
    keys <- unique(K)
    counts <- vapply(keys, function(k) sum(prior == k), integer(1L))
    type <- if (is(paths$project, "lfmmProject")) "lfmm" else "snmf"
    for (r in seq_len(repetitions)) {
        for (k in K) {
            key <- match(k, keys)
            for (d in indices) {
                number <- counts[key] + 1L
                counts[key] <- counts[key] + increment
                directory <- file.path(paths$directory, paste0("K", k),
                                       paste0("run", number))
                checkPathDirectory(directory, paths$root)
                if (!paths$replace)
                    checkNewPaths(directory)
                prefix <- file.path(directory, paste0(paths$stem, "_r", number))
                if (type == "lfmm") {
                    native.k <- sprintf("%d", as.integer(k))
                    tag <- paste0(prefix, if (all) "_a" else "_s",
                                  sprintf("%d", as.integer(d)), ".", native.k)
                    dic <- if (all) paste0(prefix, "_a.", native.k, ".dic") else
                        paste0(tag, ".dic")
                    nativePath(c(dic, paste0(tag, ".zscore")))
                    files <- c(dic, paste0(tag, ".zscore"), paste0(tag, ".lfmmClass"))
                    native <- nativePath(prefix)
                } else {
                    files <- paste0(prefix, ".", k, c(".Q", ".G", ".snmfClass"))
                    native <- nativePath(files[1:2])
                }
                if (!paths$replace)
                    checkNewPaths(files)
                runs[[length(runs) + 1L]] <- list(number = number, directory = directory,
                                                 prefix = prefix, native = native,
                                                 files = files)
            }
        }
    }
    runs
}

showProjectPath <- function(path, type)
{
    path <- normalizePath(path, winslash = "/", mustWork = TRUE)
    quoted <- encodeString(path, quote = '"')
    cat("The project is saved into:\n", path, "\n\n", sep = "")
    cat("To load the project, use:\n project = load.", type, "Project(",
        quoted, ")\n\n", sep = "")
    cat("To remove the project, use:\n remove.", type, "Project(",
        quoted, ")\n\n", sep = "")
}
