# MP0D2A layouts.tsv and ordinary.{genotypes,env}, preserved as fixture data.
mp31_layouts <- list(
  C01 = c("base", ".", "absolute"),
  C02 = c("sub", "sub", "basename"),
  C03 = c("sibling", "peer", "sibling"),
  C04 = c("sub/inside", "sub", "nested"),
  C06 = c("white space", ".", "absolute"),
  C07 = c("caf\u00e9", ".", "absolute"),
  C16 = c("base", "base/peer", "parent"),
  C17 = c("\u6f22\u5b57", ".", "absolute")
)

mp31_fixture <- function(code) {
  work <- tempfile("lea-mp31-")
  stopifnot(dir.create(work))
  work <- normalizePath(work, winslash = "/", mustWork = TRUE)
  old <- getwd()
  on.exit({
    setwd(old)
    unlink(work, recursive = TRUE)
  })
  code(work)
}

mp31_files <- function(directory, stem = "g", geno = TRUE) {
  if (!dir.exists(directory)) stopifnot(dir.create(directory, recursive = TRUE))
  genotypes <- c("001201", "011220", "120012", "212101",
                 "102210", "220100", "012021", "201012")
  files <- file.path(directory, paste0(stem, c(".lfmm", ".env", ".geno")))
  writeLines(vapply(strsplit(genotypes, ""), paste, "", collapse = " "), files[1])
  writeLines(c("1 2", "2 1", "3 4", "4 2", "5 7", "6 3", "7 8", "8 5"), files[2])
  if (geno) writeLines(genotypes, files[3])
  files
}

mp31_intercept <- function(name, dispatch) {
  f <- get(name, envir = asNamespace("LEA"))
  envir <- new.env(parent = environment(f))
  envir$.C <- dispatch
  environment(f) <- envir
  f
}

mp31_lfmm_result <- function(routine, ...) {
  stopifnot(identical(routine, "R_LFMM"))
  args <- list(...)
  prefix <- args[[2L]]
  flags <- if (args[[14L]]) paste0("_a", 1:2) else paste0("_s", args[[7L]])
  for (flag in flags)
    writeLines(rep("1 1 1", 6L), paste0(prefix, flag, ".", args[[8L]], ".zscore"))
  dic <- if (args[[14L]]) "_a" else flags[1L]
  writeLines("DIC fixture", paste0(prefix, dic, ".", args[[8L]], ".dic"))
  args$n <- 8L
  args$L <- 6L
  args$D <- 2L
  args
}

mp36_staged_path <- function(root, actual, relative) {
  expect_true(startsWith(actual, paste0(root, "/")))
  parts <- strsplit(substring(actual, nchar(root) + 2L), "/", fixed = TRUE)[[1L]]
  expect_true(startsWith(parts[1L], ".LEA-project-"))
  expect_identical(paste(parts[-1L], collapse = "/"), relative)
}

for (case in names(mp31_layouts)) {
  test_that(paste("MP0D2A", case, "preserves the three effective LFMM destinations"), {
    mp31_fixture(function(work) {
      layout <- mp31_layouts[[case]]
      fixture <- file.path(work, layout[1L])
      if (case %in% c("C07", "C17") &&
          (!isTRUE(l10n_info()[["UTF-8"]]) ||
           !dir.create(fixture, showWarnings = FALSE)))
        skip("UTF-8 locale and writable UTF-8 directory required")
      expected <- mp31_files(fixture, geno = FALSE)[1:2]
      cwd <- file.path(work, layout[2L])
      if (!dir.exists(cwd)) stopifnot(dir.create(cwd))
      setwd(cwd)
      caller <- getwd()
      original <- switch(layout[3L], absolute = expected, basename = basename(expected),
        sibling = file.path("..", "sibling", basename(expected)),
        nested = file.path("inside", basename(expected)),
        parent = file.path("..", basename(expected)))
      observed <- NULL
      fit <- mp31_intercept("lfmm", function(routine, ...) {
        args <- list(...)
        expect_identical(routine, "R_LFMM")
        observed <<- unlist(args[1:3], use.names = FALSE)
        stop("intercepted LFMM paths")
      })
      expect_error(fit(original[1], original[2], K = 1L, d = 1L, seed = 217L),
                   "intercepted LFMM paths")
      root <- normalizePath(fixture, winslash = "/", mustWork = TRUE)
      expect_identical(enc2utf8(observed[c(1L, 3L)]),
                       enc2utf8(file.path(root, c("g.lfmm", "g.env"))))
      mp36_staged_path(root, observed[2L], "g_g.lfmm/K1/run1/g_r1")
      expect_identical(getwd(), caller)
    })
  })
}

test_that("invalid inputs and destinations cause no dispatch or file changes", {
  mp31_fixture(function(work) {
    files <- mp31_files(work)
    calls <- 0L
    stop_native <- function(...) {
      calls <<- calls + 1L
      stop("unexpected native dispatch")
    }
    fit <- mp31_intercept("lfmm", stop_native)
    sn <- mp31_intercept("snmf", stop_native)
    pc <- mp31_intercept("pca", stop_native)
    marker <- file.path(work, "g.pcaProject")
    writeLines("foreign data", marker)
    before <- tools::md5sum(c(files, marker))
    snapshot <- list.files(work, all.files = TRUE, recursive = TRUE, include.dirs = TRUE)
    for (bad in list(NA_character_, "", character(), c(files[1], files[1]), 1,
                     file.path(work, "missing", "g.lfmm"), work)) {
      expect_error(fit(bad, files[2L], K = 1L), "input.file")
      expect_error(pc(bad), "input.file")
    }
    expect_error(fit(files[3L], NA_character_, K = 1L), "environment.file")
    expect_error(fit(files[1L], files[2L], K = 1L, all = TRUE, d = 1L),
                 "must be omitted or NULL")
    expect_error(sn(files[3L], 1L, Q.input.file = NA_character_), "Q.input.file")
    expect_error(sn(files[3L], 1L, Q.input.file = file.path(work, "missing.Q")),
                 "Q.input.file")
    expect_error(pc(files[1L]), "cannot be safely replaced")
    if (.Platform$OS.type != "windows") {
      Sys.chmod(files[1L], "0000")
      if (file.access(files[1L], 4L) != 0L)
        expect_error(fit(files[1L], files[2L], K = 1L), "not a readable regular file")
      Sys.chmod(files[1L], "0600")
    }
    expect_identical(calls, 0L)
    expect_identical(tools::md5sum(c(files, marker)), before)
    expect_identical(list.files(work, all.files = TRUE, recursive = TRUE,
                                include.dirs = TRUE), snapshot)
  })
})

test_that("LFMM continues the same project and distinguishes environment homonyms", {
  mp31_fixture(function(work) {
    name <- if (.Platform$OS.type == "windows") "root spaced" else 'root "quoted"'
    files <- mp31_files(file.path(work, name))
    other <- file.path(work, "elsewhere")
    stopifnot(dir.create(other))
    decoy <- file.path(other, "g.env")
    writeLines("2 1", decoy)
    setwd(other)
    caller <- getwd()
    calls <- 0L
    lf <- mp31_intercept("lfmm", function(...) {
      calls <<- calls + 1L
      mp31_lfmm_result(...)
    })
    messages <- capture.output(
      project <- suppressMessages(lf(files[1L], files[2L], K = 1L, d = 1L, seed = 217L)))
    metadata <- file.path(dirname(files[1L]), "g_g.lfmmProject")
    command <- grep("project = load.lfmmProject", messages, fixed = TRUE, value = TRUE)
    expect_identical(eval(parse(text = command))@environment.file, "g.env")

    before <- tools::md5sum(c(metadata, decoy, files[2L]))
    expect_error(lf(files[1L], decoy, K = 1L, d = 1L), "different environment file")
    expect_identical(tools::md5sum(c(metadata, decoy, files[2L])), before)
    expect_identical(calls, 1L)
    foreign <- file.path(dirname(metadata), "g_g.lfmm", "foreign.txt")
    writeLines("keep", foreign)
    expect_error(lf(files[1L], files[2L], K = 1L, d = 1L, project = "new"),
                 "Unrecognized members")
    expect_identical(tools::md5sum(c(metadata, decoy, files[2L])), before)
    expect_identical(calls, 1L)
    expect_true(file.remove(foreign))

    equivalent <- file.path(dirname(files[2L]), "..", basename(dirname(files[2L])), "g.env")
    capture.output(project <- suppressMessages(lf(files[1L], equivalent,
      K = 1L, d = 1L, seed = 217L)))
    expect_length(project@runs, 2L)
    expect_identical(calls, 2L)
    expect_identical(getwd(), caller)
  })
})

test_that("ordinary symbolic aliases resolve but output links are refused", {
  mp31_fixture(function(work) {
    files <- mp31_files(file.path(work, "input"))
    alias <- file.path(work, "alias")
    if (!isTRUE(suppressWarnings(file.symlink(dirname(files[1L]), alias))))
      skip("Symbolic directory links unavailable")
    expect_identical(LEA:::inputPath(file.path(alias, "g.lfmm"), "input.file", work,
                                    "lfmm"),
                     normalizePath(files[1L], winslash = "/", mustWork = TRUE))
    outside <- file.path(work, "outside")
    stopifnot(dir.create(outside), file.create(file.path(outside, "marker")))
    if (!isTRUE(suppressWarnings(file.symlink(outside,
                                             file.path(dirname(files[1L]), "g.pca")))))
      skip("Symbolic destination links unavailable")
    pc <- mp31_intercept("pca", function(...) stop("unexpected dispatch"))
    expect_error(pc(files[1L]), "Invalid project directory")
    expect_identical(list.files(outside), "marker")
  })
})

test_that("PCA stores project metadata with the actual outputs", {
  mp31_fixture(function(work) {
    files <- mp31_files(file.path(work, "data"), "with space.and.dots")
    setwd(work)
    caller <- getwd()
    actual <- NULL
    pc <- mp31_intercept("pca", function(routine, ...) {
      expect_identical(routine, "R_pca")
      args <- list(...)
      actual <<- unlist(args[1:5], use.names = FALSE)
      args$n <- 8L
      args$L <- 6L
      for (path in actual[2:5])
        writeLines(rep("1", 8L), path)
      args
    })
    capture.output(project <- pc(file.path("data", basename(files[1L])), K = 1L))
    output <- file.path(dirname(files[1L]), "with space.and.dots.pca")
    expect_identical(actual[1L], files[1L])
    for (i in seq_along(actual[-1L]))
      mp36_staged_path(dirname(files[1L]), actual[i + 1L],
                       file.path(basename(output), paste0("with space.and.dots.",
                         c("eigenvalues", "eigenvectors", "sdev", "projections")[i])))
    metadata <- file.path(dirname(files[1L]), "with space.and.dots.pcaProject")
    expect_identical(load.pcaProject(metadata), project)
    expect_false(file.exists(file.path(work, basename(metadata))))
    expect_identical(getwd(), caller)
  })
})

test_that("sNMF dispatch uses an absolute Q argument and preserves the empty sentinel", {
  mp31_fixture(function(work) {
    files <- mp31_files(file.path(work, "input"))
    q <- file.path(work, "initial.Q")
    writeLines(rep("1", 6L), q)
    setwd(work)
    observed <- list()
    sn <- mp31_intercept("snmf", function(routine, ...) {
      expect_identical(routine, "R_sNMF")
      args <- list(...)
      observed <<- unname(args[c(1L, 10L, 11L, 12L)])
      stop("intercepted sNMF paths")
    })
    expect_error(sn(files[3L], K = 1L, Q.input.file = "./initial.Q", seed = 1L),
                 "intercepted sNMF paths")
    expect_identical(observed[1:2], list(files[3L], q))
    mp36_staged_path(dirname(files[3L]), observed[[3L]], "g.snmf/K1/run1/g_r1.1.Q")
    mp36_staged_path(dirname(files[3L]), observed[[4L]], "g.snmf/K1/run1/g_r1.1.G")
    another <- mp31_files(file.path(work, "another"))
    expect_error(sn(another[3L], K = 1L, seed = 1L), "intercepted sNMF paths")
    expect_identical(observed[[2L]], "")
  })
})

test_that("LFMM preflights all scheduled run destinations", {
  mp31_fixture(function(work) {
    files <- mp31_files(work)
    calls <- 0L
    lf <- mp31_intercept("lfmm", function(...) {
      calls <<- calls + 1L
      mp31_lfmm_result(...)
    })
    capture.output(suppressMessages(lf(files[1L], files[2L], K = 1L, d = 1L, seed = 217L)))
    metadata <- file.path(work, "g_g.lfmmProject")
    occupied <- file.path(work, "g_g.lfmm/K1/run3")
    stopifnot(dir.create(occupied))
    marker <- file.path(occupied, "foreign")
    writeLines("keep", marker)
    before <- tools::md5sum(c(metadata, marker))
    expect_error(lf(files[1L], files[2L], K = 1L, d = 1L, repetitions = 2L),
                 "Unrecognized members")
    expect_false(file.exists(file.path(work, "g_g.lfmm/K1/run2")))
    expect_identical(tools::md5sum(c(metadata, marker)), before)
    expect_identical(calls, 1L)

  })
})

test_that("unrecognized project metadata is refused without native dispatch or mutation", {
  mp31_fixture(function(work) {
    files <- mp31_files(work)
    metadata <- file.path(work, "g_g.lfmmProject")
    writeLines('quote("not a project record")', metadata)
    before <- tools::md5sum(c(files, metadata))
    lf <- mp31_intercept("lfmm", function(...) stop("unexpected native dispatch"))
    expect_error(lf(files[1L], files[2L], K = 1L, d = 1L),
                 "Unsupported project metadata")
    expect_identical(tools::md5sum(c(files, metadata)), before)
    expect_false(dir.exists(file.path(work, "g_g.lfmm")))
  })
})

test_that("LFMM joint-mode spellings prepare the same ordinary destinations", {
  for (explicit_null in c(FALSE, TRUE)) {
    mp31_fixture(function(work) {
      files <- mp31_files(work)
      observed <- NULL
      lf <- mp31_intercept("lfmm", function(routine, ...) {
        expect_identical(routine, "R_LFMM")
        args <- list(...)
        observed <<- unlist(args[1:3], use.names = FALSE)
        expect_identical(args[[14L]], 1L)
        mp31_lfmm_result(routine, ...)
      })
      args <- list(files[1L], files[2L], K = 1L, all = TRUE, seed = 217L)
      if (explicit_null) args["d"] <- list(NULL)
      capture.output(project <- suppressMessages(do.call(lf, args)))
      expect_identical(observed[c(1L, 3L)], files[1:2])
      mp36_staged_path(work, observed[2L], "g_g.lfmm/K1/run1/g_r1")
      expect_length(project@runs, 2L)
      expect_identical(load.lfmmProject(file.path(work, "g_g.lfmmProject")), project)
    })
  }
})

test_that("a root caller and similarly prefixed roots do not change path identity", {
  mp31_fixture(function(work) {
    fixture <- file.path(work, "data")
    files <- mp31_files(fixture)
    adjacent <- file.path(work, "data-extra")
    decoy <- mp31_files(adjacent)
    writeLines("1 2", decoy[2L])
    for (cwd in c(dirname(work), adjacent)) {
      setwd(cwd)
      expect_identical(LEA:::inputPath(files[2L], "environment.file", getwd(), "env"),
                       files[2L])
      expect_false(identical(readLines(files[2L]), readLines(decoy[2L])))
    }
    if (.Platform$OS.type != "windows") {
      setwd("/")
      expect_identical(LEA:::inputPath(files[2L], "environment.file", getwd(), "env"),
                       files[2L])
      expect_identical(getwd(), "/")
    }
    missing_parent <- file.path(work, "missing")
    expect_error(LEA:::checkPathDirectory(file.path(missing_parent, "child"), missing_parent),
                 "Project parent is not writable")
    expect_false(file.exists(missing_parent))
    expect_error(LEA:::checkPathDirectory(file.path(files[2L], "child"), fixture),
                 "Invalid project directory")
  })
})

test_that("sNMF continuation preserves prior runs and publishes the last entropy mask", {
  fixture <- test_path("fixtures", "native-seed", "tiny.geno.txt")
  mp31_fixture(function(work) {
    input <- file.path(work, "tiny.geno")
    stopifnot(file.copy(fixture, input))
    project.file <- file.path(work, "tiny.snmfProject")
    output <- file.path(work, "tiny.snmf")
    mask <- file.path(output, "masked", "tiny_I.geno")

    capture.output(snmf(input, K = 2L, seed = 42L, iterations = 80L,
                                 CPU = 1L, entropy = TRUE, project = "new"))
    first <- load.snmfProject(project.file)
    expect_true(file.exists(mask))
    old.files <- c(input, mask, file.path(output, "K2", "run1",
      c("tiny_r1.2.Q", "tiny_r1.2.G", "tiny_r1.2.snmfClass")))
    expect_true(all(file.exists(old.files)))
    hashes <- tools::md5sum(old.files)
    mtimes <- file.info(old.files)$mtime

    capture.output(continued <- snmf(input, K = 2L, seed = c(42L, 43L),
      iterations = 80L, CPU = 1L, entropy = FALSE, project = "continue", repetitions = 2L))
    refs <- paste0("K2/run", 1:3, "/tiny_r", 1:3, ".2.snmfClass")
    expect_identical(continued@snmfClass.files, refs)
    expect_true(all(file.exists(file.path(output, refs))))
    for (run in 2:3) {
      leaf <- paste0("tiny_r", run, ".2", c(".Q", ".G"))
      expect_true(all(file.exists(file.path(output, "K2", paste0("run", run), leaf))))
    }
    expect_identical(vapply(continued@runs, slot, integer(1L), name = "run"), 1:3)
    expect_identical(continued@runs[[1L]], first@runs[[1L]])
    expect_identical(load.snmfProject(project.file), continued)
    expect_identical(tools::md5sum(old.files), hashes)
    expect_identical(file.info(old.files)$mtime, mtimes)

    protected <- setdiff(old.files, mask)
    before <- tools::md5sum(protected)
    capture.output(updated <- snmf(input, K = c(2L, 1L), iterations = 80L, CPU = 1L,
                                    entropy = TRUE, project = "continue",
                                    repetitions = 2L, seed = c(44L, 45L)))
    observed.seed <- .Random.seed
    observed.next <- runif(5L)
    expect_length(updated@runs, 7L)
    expect_identical(load.snmfProject(project.file), updated)
    expect_identical(tools::md5sum(protected), before)
    ce <- cross.entropy(updated, K = 2L, run = 4:5)
    expect_length(ce, 2L)
    expect_true(all(is.finite(ce)))
    expect_identical(list.files(file.path(output, "masked")), basename(mask))
    # Independent fresh single-repetition reference with the same final seed
    # and K order. The shared mask is generated once for both K.
    reference <- file.path(work, "reference")
    stopifnot(dir.create(reference), file.copy(input, reference))
    capture.output(ref <- snmf(file.path(reference, basename(input)),
      K = c(2L, 1L), entropy = TRUE, iterations = 80L, CPU = 1L, seed = 45L))
    reference.seed <- .Random.seed
    reference.next <- runif(5L)
    expect_identical(observed.seed, reference.seed)
    expect_identical(observed.next, reference.next)
    expect_identical(readLines(mask), readLines(file.path(reference, "tiny.snmf/masked/tiny_I.geno")))
    for (k in c(2L, 1L)) {
      last <- if (k == 2L) 5L else 2L
      expect_identical(Q(updated, K = k, run = last), Q(ref, K = k, run = 1L))
      expect_identical(G(updated, K = k, run = last), G(ref, K = k, run = 1L))
      expect_identical(unname(cross.entropy(updated, K = k, run = last)),
                       unname(cross.entropy(ref, K = k, run = 1L)))
    }
    capture.output(archive <- export.snmfProject(project.file))
    destination <- file.path(work, "import")
    stopifnot(dir.create(destination))
    capture.output(imported <- import.snmfProject(archive, destination))
    expect_identical(Q(imported, K = 2L, run = 5L), Q(updated, K = 2L, run = 5L))
    expect_identical(G(imported, K = 2L, run = 5L), G(updated, K = 2L, run = 5L))
    expect_identical(cross.entropy(imported, K = 2L), cross.entropy(updated, K = 2L))
    expect_identical(readLines(file.path(destination, "tiny.snmf/masked/tiny_I.geno")),
                     readLines(mask))
  })
})

test_that("VCF to LFMM conversion preflights every destination before dispatch", {
  mp31_fixture(function(work) {
    data <- file.path(work, "VCF data")
    stopifnot(dir.create(data))
    stem <- file.path(data, "tiny.multi")
    source <- paste0(stem, ".vcf")
    writeLines("fixture used only with intercepted conversions", source)
    expected <- paste0(stem, c(".lfmm", ".geno", ".vcfsnp", ".removed"))
    calls <- list()

    fit <- mp31_intercept("pca", function(routine, input, output, ...) {
      calls[[length(calls) + 1L]] <<- c(routine, input, output)
      switch(routine,
        R_vcf2geno = {
          writeLines(c("02", "10"), output)
          writeLines("SNP fixture", sub("\\.geno$", ".vcfsnp", output))
          writeLines(character(), sub("\\.geno$", ".removed", output))
        },
        R_geno2lfmm = writeLines(c("0 2", "1 0"), output),
        R_pca = {
          args <- list(...)
          for (path in c(output, unlist(args[1:3], use.names = FALSE)))
            writeLines(c("1", "1"), path)
          return(list(n = 2L, L = 2L, K = 1L))
        },
        stop("unexpected dispatch"))
    })
    sandbox <- environment(fit)
    for (name in c("convertAnalysisInput", "vcf2geno", "geno2lfmm")) {
      fn <- get(name, envir = asNamespace("LEA"))
      environment(fn) <- sandbox
      assign(name, fn, envir = sandbox)
    }

    for (i in seq_along(expected)) {
      occupied <- expected[i]
      if (i == 1L)
        stopifnot(dir.create(occupied))
      else
        writeLines("foreign file", occupied)
      protected <- if (i == 1L) source else c(source, occupied)
      before <- tools::md5sum(protected)
      expect_error(fit(source, K = 1L), basename(occupied), fixed = TRUE)
      expect_length(calls, 0L)
      expect_identical(tools::md5sum(protected), before)
      expect_setequal(list.files(data), basename(c(source, occupied)))
      if (i == 1L)
        unlink(occupied, recursive = TRUE)
      else
        unlink(occupied)
    }

    setwd(work)
    input <- file.path("VCF data", basename(source))
    plan <- LEA:::analysisInput(input, getwd(), "lfmm")
    expect_identical(plan$outputs, expected)
    capture.output(fit(input, K = 1L))
    expect_identical(vapply(calls, `[[`, character(1), 1L), c("R_vcf2geno", "R_geno2lfmm", "R_pca"))
    expect_identical(calls[[1L]][2L], source)
    mp36_staged_path(data, calls[[1L]][3L], basename(expected[2L]))
    expect_identical(calls[[2L]][2L], calls[[1L]][3L])
    mp36_staged_path(data, calls[[2L]][3L], basename(expected[1L]))
    expect_identical(calls[[3L]][2L], calls[[2L]][3L])
    mp36_staged_path(data, calls[[3L]][3L], "tiny.multi.pca/tiny.multi.eigenvalues")
    expect_true(all(file.exists(expected)))
    expect_identical(readLines(expected[2L]), c("02", "10"))
    expect_identical(readLines(expected[1L]), c("0 2", "1 0"))
  })
})

test_that("complete LFMM replacement and scoped force preserve the project contract", {
  mp31_fixture(function(work) {
    files <- mp31_files(work)
    fit <- mp31_intercept("lfmm", mp31_lfmm_result)
    capture.output(original <- suppressMessages(fit(files[1L], files[2L], K = 1L,
      d = 1L, seed = 217L)))
    header <- file.path(work, "g_g.lfmmProject")
    score <- file.path(work, "g_g.lfmm/K1/run1", original@runs[[1L]]@zscore.file)
    hashes <- tools::md5sum(score)
    # Force same resolved target with modified date and compatible dimensions.
    writeLines(rev(readLines(files[2L])), files[2L])
    Sys.setFileTime(files[2L], Sys.time() + 60)
    expect_error(fit(files[1L], files[2L], 1L, d = 1L), "modified since creation")
    expect_warning(capture.output(continued <- suppressMessages(fit(files[1L], files[2L],
      1L, d = 1L, project = "force", seed = 217L))), "same compatible")
    expect_identical(tools::md5sum(score), hashes)
    expect_length(load.lfmmProject(header)@runs, 2L)
    writeLines("1 2", files[2L])
    expect_error(fit(files[1L], files[2L], 1L, d = 1L, project = "force"),
                 "Incompatible project input dimensions")
    writeLines(rep("1 2", 8L), files[2L])
    capture.output(replaced <- suppressMessages(fit(files[1L], files[2L], 1L, all = TRUE,
      project = "new", seed = 217L)))
    expect_length(replaced@runs, 2L)
    expect_identical(load.lfmmProject(header), replaced)
    expect_false(dir.exists(file.path(work, "g_g.lfmm/K1/run2")))
  })
})

test_that("verified archives reopen from renamed ZIPs and a different root", {
  mp31_fixture(function(work) {
    ambient <- function() stop("ZIP password callback must not be evaluated")
    previous <- options(zip_password = ambient)
    on.exit(options(previous), add = TRUE)
    files <- mp31_files(file.path(work, "source"))
    external <- file.path(work, "env")
    stopifnot(dir.create(external), file.copy(files[2L], external))
    env <- file.path(external, basename(files[2L]))
    lf <- mp31_intercept("lfmm", mp31_lfmm_result)
    capture.output(fit <- suppressMessages(lf(files[1L], env, 1L, all = TRUE,
                                             seed = 217L)))
    header <- file.path(fit@projDir, fit@lfmmProject.file)
    hashes <- tools::md5sum(c(header, env, files[1L]))
    caller <- getwd()
    capture.output(archive <- export.lfmmProject(header))
    expect_identical(getwd(), caller)
    expect_identical(tools::md5sum(c(header, env, files[1L])), hashes)
    renamed <- file.path(work, "renamed.zip")
    stopifnot(file.copy(archive, renamed))
    destination <- file.path(work, "destination")
    stopifnot(dir.create(destination))
    capture.output(reopened <- import.lfmmProject(renamed, destination))
    expect_identical(getwd(), caller)
    expect_identical(reopened@projDir, paste0(destination, "/"))
    expect_identical(reopened@environment.file, basename(env))
    expect_identical(reopened@lfmmClass.files, fit@lfmmClass.files)
    expect_identical(reopened@runs, fit@runs)
    expect_identical(readLines(file.path(destination, reopened@environment.file)), readLines(env))
    expect_identical(load.lfmmProject(file.path(destination, reopened@lfmmProject.file)), reopened)

    capture.output(pc <- pca(files[1L], K = 1L))
    capture.output(archive <- export.pcaProject(file.path(pc@projDir, pc@pcaProject.file)))
    target <- file.path(work, "pca-import")
    stopifnot(dir.create(target))
    capture.output(imported <- import.pcaProject(archive, target))
    expect_identical(pc$eigenvalues, imported$eigenvalues)
    expect_identical(pc$eigenvectors, imported$eigenvectors)
    expect_identical(pc$sdev, imported$sdev)
    expect_identical(pc$projections, imported$projections)
    expect_identical(getwd(), caller)
    expect_identical(getOption("zip_password"), ambient)
  })
})

test_that("project publication adds exactly one private native entry", {
  registered <- getDLLRegisteredRoutines(getLoadedDLLs()[["LEA"]])
  expect_length(registered$.C, 13L)
  expect_setequal(names(registered$.Call), c("lea_validate_planned_paths", "lea_project_path"))
  expect_identical(registered$.Call[["lea_validate_planned_paths"]]$numParameters, 1L)
  expect_identical(registered$.Call[["lea_project_path"]]$numParameters, 4L)
})

test_that("archive input dimensions agree with stored scientific dimensions", {
  mp31_fixture(function(work) {
    files <- mp31_files(file.path(work, "source"))
    lf <- mp31_intercept("lfmm", mp31_lfmm_result)
    capture.output(fit <- suppressMessages(lf(files[1L], files[2L], 1L, all = TRUE,
                                             seed = 217L)))
    header <- file.path(fit@projDir, fit@lfmmProject.file)
    capture.output(archive <- export.lfmmProject(header))
    before <- tools::md5sum(archive)
    env <- readLines(files[2L])
    writeLines(rep("1", 8L), files[2L])
    expect_error(export.lfmmProject(header, force = TRUE), "Incompatible project input dimensions")
    expect_identical(tools::md5sum(archive), before)

    # Repack the coherent historical layout with an incoherent environment.
    unpacked <- file.path(work, "unpacked")
    stopifnot(dir.create(unpacked))
    zip::unzip(archive, exdir = unpacked)
    writeLines(rep("1", 8L), file.path(unpacked, basename(files[2L])))
    malformed <- file.path(work, "dimensions.zip")
    zip::zipr(malformed, list.files(unpacked), root = unpacked)
    destination <- file.path(work, "destination")
    stopifnot(dir.create(destination))
    expect_error(import.lfmmProject(malformed, destination), "Incompatible project input dimensions")
    expect_length(list.files(destination, all.files = TRUE, no.. = TRUE), 0L)
    writeLines(env, files[2L])
    writeLines("0 1", files[1L])
    expect_error(export.lfmmProject(header, force = TRUE), "Incompatible project input dimensions")
    expect_identical(tools::md5sum(archive), before)
  })
})

test_that("historical Tracy-Widom cache is preserved by archive and removal", {
  mp31_fixture(function(work) {
    files <- mp31_files(work)
    capture.output(pc <- pca(files[1L], K = 1L))
    header <- file.path(work, pc@pcaProject.file)
    cache <- file.path(work, pc@pcaDir, "gtracywidom")
    writeLines(c("value", "1"), cache)
    expect_identical(tracy.widom(pc), read.table(cache, header = TRUE))
    capture.output(archive <- export.pcaProject(header))
    target <- file.path(work, "imported")
    stopifnot(dir.create(target))
    capture.output(imported <- import.pcaProject(archive, target))
    expect_identical(tracy.widom(imported), read.table(cache, header = TRUE))
    capture.output(remove.pcaProject(header))
    expect_false(file.exists(header))
    expect_false(dir.exists(file.path(work, pc@pcaDir)))
    expect_true(all(file.exists(files)))
    expect_true(file.exists(archive))
  })
})

test_that("combination preserves complete source and removes only owned target", {
  mp31_fixture(function(work) {
    first <- mp31_files(file.path(work, "first"))
    second <- mp31_files(file.path(work, "second"))
    lf <- mp31_intercept("lfmm", mp31_lfmm_result)
    capture.output(a <- suppressMessages(lf(first[1L], first[2L], 1L, all = TRUE, seed = 217L)))
    capture.output(b <- suppressMessages(lf(second[1L], second[2L], 1L, all = TRUE, seed = 217L)))
    dest <- file.path(a@projDir, a@lfmmProject.file)
    source <- file.path(b@projDir, b@lfmmProject.file)
    protected <- list.files(b@projDir, recursive = TRUE, full.names = TRUE)
    before <- tools::md5sum(protected)
    capture.output(combine.lfmmProject(dest, source))
    expect_length(load.lfmmProject(dest)@runs, 4L)
    expect_identical(tools::md5sum(protected), before)
    capture.output(remove.lfmmProject(dest))
    expect_false(file.exists(dest))
    expect_true(all(file.exists(first)))
    expect_identical(tools::md5sum(protected), before)
  })
})

test_that("ZIP lookup and closed-file CRC verification preserve UTF-8 and empty files", {
  mp31_fixture(function(work) {
    if (!isTRUE(l10n_info()[["UTF-8"]]))
      skip("UTF-8 locale required for the non-ASCII ZIP witness")
    stage <- LEA:::newProjectStage(work)
    on.exit(LEA:::closeProjectStage(stage), add = TRUE)
    source <- file.path(stage$path, "source")
    destination <- file.path(stage$path, "destination")
    stopifnot(dir.create(source), dir.create(destination))
    names <- c("plain", "caf\u00e9", "empty")
    writeLines("alpha", file.path(source, names[1L]))
    writeLines("beta", file.path(source, names[2L]))
    stopifnot(file.create(file.path(source, names[3L])))
    archive <- file.path(stage$path, "input.zip")
    LEA:::projectZipCall(zip::zipr(archive, names, root = source))
    before <- tools::md5sum(archive)
    plan <- LEA:::inspectProjectZip(archive, destination)
    expect_setequal(plan$keys, enc2utf8(names))
    LEA:::extractProjectZip(archive, plan, destination)
    LEA:::verifyProjectZipFiles(plan, destination, names)
    LEA:::checkZipExtraction(plan, destination)
    expect_identical(unname(tools::md5sum(file.path(source, names))),
                     unname(tools::md5sum(file.path(destination, names))))
    expect_identical(tools::md5sum(archive), before)
    expect_false(any(startsWith(list.files(stage$path), "verify-crc-")))
  })
})

test_that("project metadata preserves exact double values in historical literal format", {
  mp31_fixture(function(work) {
    when <- structure(1797931234.123456, class = c("POSIXct", "POSIXt"))
    lf <- new("lfmmProject", lfmmProject.file = "g_g.lfmmProject",
              projDir = paste0(work, "/"), lfmmDir = "g_g.lfmm/",
              input.file = "g.lfmm", environment.file = "g.env",
              n = 8L, L = 6L, D = 2L, creationTime = when)
    sn <- new("snmfProject", snmfProject.file = "g.snmfProject",
              projDir = paste0(work, "/"), snmfDir = "g.snmf/",
              input.file = "g.geno", n = 8L, L = 6L, creationTime = when)
    pc <- new("pcaProject", pcaProject.file = "g.pcaProject",
              projDir = paste0(work, "/"), pcaDir = "g.pca/",
              input.file = "g.lfmm", n = 8L, L = 6L, K = 1L,
              center = TRUE, scale = FALSE)
    stage <- LEA:::newProjectStage(work)
    on.exit(LEA:::closeProjectStage(stage), add = TRUE)
    for (type in c("lfmm", "snmf", "pca")) {
      object <- switch(type, lfmm = lf, snmf = sn, pca = pc)
      path <- LEA:::stageProjectHeader(stage, object, type)
      expect_identical(LEA:::readProjectData(path, paste0(type, "Project")), object)
    }

    lc <- new("lfmmClass", epsilon.noise = 1 / 3, epsilon.b = 1000.0000000000002,
              deviance = 0.12345678901234567, DIC = 1797931234.123456, seed = 217)
    sc <- new("snmfClass", alpha = 0.12345678901234567, tolerance = 1 / 3,
              percentage = 0.05, crossEntropy = 0.9876543210987654)
    lf.path <- file.path(stage$path, "g.lfmmClass")
    sn.path <- file.path(stage$path, "g.snmfClass")
    LEA:::save.lfmmClass(lc, lf.path)
    LEA:::save.snmfClass(sc, sn.path)
    expect_identical(LEA:::readProjectData(lf.path, "lfmmClass"), lc)
    expect_identical(LEA:::readProjectData(sn.path, "snmfClass"), sc)

    # Decimal metadata emitted by the historical writer remain accepted.
    lf@creationTime <- structure(1797931234, class = c("POSIXct", "POSIXt"))
    legacy <- file.path(stage$path, "legacy.lfmmProject")
    dput(lf, legacy)
    expect_identical(LEA:::readProjectData(legacy, "lfmmProject"), lf)
    LEA:::writeProjectData(lf, legacy)
    expect_identical(LEA:::readProjectData(legacy, "lfmmProject"), lf)
  })
})

test_that("sNMF and PCA reload metadata exactly after targeted fits", {
  fixtures <- test_path("fixtures", "native-seed")
  mp31_fixture(function(work) {
    geno <- file.path(work, "tiny.geno")
    input <- file.path(work, "tiny.lfmm")
    stopifnot(file.copy(file.path(fixtures, "tiny.geno.txt"), geno),
              file.copy(file.path(fixtures, "tiny.lfmm.txt"), input))
    capture.output(sn <- snmf(geno, K = 2L, seed = 42L, iterations = 80L,
                               CPU = 1L, entropy = TRUE))
    expect_identical(load.snmfProject(file.path(work, sn@snmfProject.file)), sn)
    capture.output(pc <- pca(input, K = 2L))
    expect_identical(load.pcaProject(file.path(work, pc@pcaProject.file)), pc)
  })
})
