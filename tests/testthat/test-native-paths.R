native_path_fixture <- function(run) {
  work <- tempfile("lea-native-path-")
  stopifnot(dir.create(work))
  on.exit(unlink(work, recursive = TRUE))
  fixture <- normalizePath(test_path("fixtures", "native-seed"), mustWork = TRUE)
  run(normalizePath(work, winslash = "/", mustWork = TRUE), fixture)
}

native_path_lfmm <- function(geno, prefix, env, all = FALSE, d = 1L, k = 0L) {
  set.seed(42L)
  invisible(.C("R_LFMM", geno, prefix, env, integer(1), integer(1), integer(1),
               d, k, 12L, 6L, 1L, 42L, 0L, as.integer(all), double(1),
               double(1), 0.001, 1000, TRUE, PACKAGE = "LEA"))
}

native_path_snmf <- function(geno, q, g, initial = "", mask = 0) {
  set.seed(42L)
  invisible(.C("R_sNMF", geno, 2L, 10, 0.0001, mask, 30L, 42L,
               2L, 1L, initial, q, g, 0L, double(1), double(1),
               integer(1), integer(1), PACKAGE = "LEA"))
}

# Create deep directories with short components and a file or prefix of
# exactly the requested byte length. Probe the OS before calling native LEA.
native_path_at <- function(root, bytes, leaf) {
  available <- bytes - nchar(root, type = "bytes") -
    nchar(leaf, type = "bytes") - 2L
  stopifnot(available >= 3L)
  components <- rep(strrep("f", 79L), (available - 1L) %/% 80L)
  tail <- strrep("x", available - 80L * length(components))
  parent <- do.call(file.path, as.list(c(root, components, tail)))
  if (!dir.exists(parent) && !dir.create(parent, recursive = TRUE, showWarnings = FALSE))
    skip("Filesystem cannot create the long-path parent")
  result <- file.path(parent, leaf)
  expect_identical(nchar(result, type = "bytes"), bytes)
  result
}

native_path_probe <- function(paths) {
  for (path in paths) {
    if (!file.create(path, showWarnings = FALSE))
      skip("Filesystem cannot create the requested leaf")
  }
  unlink(paths)
}

test_that("LFMM preserves complete native univariate and joint destinations", {
  native_path_fixture(function(root, fixture) {
    input <- file.path(root, "fixture.lfmm")
    env <- file.path(root, "fixture.env")
    stopifnot(file.copy(file.path(fixture, "tiny.lfmm.txt"), input),
              file.copy(file.path(fixture, "tiny.env.txt"), env))
    for (joint in c(FALSE, TRUE)) {
      # Check both old leaf boundaries plus the former 512-byte input limit.
      suffixes <- if (joint) c("_a.0.dic", "_a1.0.zscore", "_a2.0.zscore") else
        c("_s1.0.dic", "_s1.0.zscore")
      boundaries <- 511L - nchar(suffixes[1:2], type = "bytes")
      mode_root <- file.path(root, if (joint) "joint" else "single")
      stopifnot(dir.create(mode_root))
      for (bytes in sort(unique(c(boundaries - 1L, boundaries,
                                  boundaries + 1L, 510:513, 700L)))) {
        stem <- native_path_at(mode_root, bytes, if (joint) "joint.prefix" else "single.prefix")
        outputs <- paste0(stem, suffixes)
        native_path_probe(outputs)
        native_path_lfmm(input, stem, env, all = joint)
        expect_true(all(file.info(outputs)$size > 0L))
        expect_setequal(list.files(dirname(stem)), basename(outputs))
      }
    }
    # Two decimal covariate digits in both joint and univariate modes.
    x <- seq_len(30L)
    write.table(vapply(1:10, function(i) sin(i * x), numeric(30)),
                env, row.names = FALSE, col.names = FALSE)
    suffixes <- c("_s10.10.dic", "_s10.10.zscore", "_a.0.dic",
                  paste0("_a", 1:10, ".0.zscore"))
    limits <- 511L - nchar(suffixes[c(2L, 13L)], type = "bytes")
    for (bytes in sort(unique(c(limits - 1L, limits, limits + 1L, 620L)))) {
      stem <- native_path_at(root, bytes, "wide.indices")
      outputs <- paste0(stem, suffixes)
      native_path_probe(outputs)
      native_path_lfmm(input, stem, env, d = 10L, k = 10L)
      native_path_lfmm(input, stem, env, all = TRUE)
      expect_setequal(list.files(dirname(stem)), basename(outputs))
      expect_true(all(file.info(outputs)$size > 0L))
    }
  })
})

test_that("native input, Q initialization, G/Q and mask paths cross 512 bytes", {
  native_path_fixture(function(root, fixture) {
    if (isTRUE(l10n_info()[["UTF-8"]])) {
      unicode <- file.path(root, "caf\u00e9 \u6f22\u5b57.multi.dots")
      if (!dir.create(unicode, showWarnings = FALSE))
        skip("Filesystem cannot create the UTF-8 test directory")
      root <- normalizePath(unicode, winslash = "/", mustWork = TRUE)
      expect_gt(nchar(root, type = "bytes"), nchar(root, type = "chars"))
    }
    previous <- character()
    # Replacing .geno with _I.geno adds two bytes. A 509-byte
    # input thus used all 512 bytes of the old mask buffer, including NUL.
    for (bytes in c(508:513, 700L)) {
      geno <- native_path_at(root, bytes, "test.data.geno")
      lfmm <- paste0(substr(geno, 1L, nchar(geno) - 5L), ".lfmm")
      env <- native_path_at(root, bytes, "environment.env")
      mask <- sub("\\.geno$", "_I.geno", geno)
      q <- native_path_at(root, bytes, "coefficients.Q")
      g <- native_path_at(root, bytes, "frequencies.G")
      qi <- native_path_at(root, bytes, "initial.data.Q")
      stem <- file.path(dirname(geno), "result")
      native_path_probe(c(geno, lfmm, env, mask, qi, q, g,
                          paste0(stem, c("_s1.0.dic", "_s1.0.zscore"))))
      stopifnot(file.copy(file.path(fixture, "tiny.geno.txt"), geno),
                file.copy(file.path(fixture, "tiny.lfmm.txt"), lfmm),
                file.copy(file.path(fixture, "tiny.env.txt"), env))
      writeLines(rep("0.4 0.6", 30L), qi)
      keep <- tools::md5sum(c(geno, lfmm, env, qi))
      native_path_lfmm(lfmm, stem, env)
      native_path_snmf(geno, q, g, initial = qi)
      expect_true(all(file.info(c(q, g))$size > 0L))
      expect_false(file.exists(mask))
      unlink(c(q, g))
      native_path_snmf(geno, q, g, mask = 0.1)
      expect_true(all(file.info(c(mask, q, g))$size > 0L))
      expect_identical(tools::md5sum(c(geno, lfmm, env, qi)), keep)
      expect_setequal(list.files(root, recursive = TRUE, full.names = TRUE),
                      c(geno, lfmm, env, qi, mask, q, g,
                        paste0(stem, c("_s1.0.dic", "_s1.0.zscore")),
                        previous))
      previous <- list.files(root, recursive = TRUE, full.names = TRUE)
    }
  })
})

test_that("VCF auxiliary destinations follow the complete native path", {
  native_path_fixture(function(root, fixture) {
    path <- native_path_at(root, 565L, "sample.vcf")
    dest <- file.path(dirname(path), "converted.data.geno")
    side <- file.path(dirname(path), paste0("converted.data", c(".vcfsnp", ".removed")))
    lfmm <- file.path(dirname(path), "converted.data.lfmm")
    native_path_probe(c(path, dest, side, lfmm))
    writeLines(c("##fileformat=VCFv4.2",
      "#CHROM\tPOS\tID\tREF\tALT\tQUAL\tFILTER\tINFO\tFORMAT\ta\tb",
      "1\t1\ts1\tA\tG\t.\tPASS\t.\tGT\t0/0\t0/1",
      "1\t2\ts2\tAA\tC\t.\tPASS\t.\tGT\t1/1\t0/1"), path)
    invisible(.C("R_vcf2geno", path, dest, 0L, 0L, PACKAGE = "LEA"))
    expect_identical(readLines(dest), "01")
    expect_true(grepl("s1", readLines(side[1L]), fixed = TRUE))
    expect_true(grepl("s2", readLines(side[2L]), fixed = TRUE))
    expect_identical(geno2lfmm(dest, lfmm), lfmm)
    expect_equal(scan(lfmm, quiet = TRUE), c(0, 1))
    expect_setequal(list.files(dirname(path)), basename(c(path, dest, side, lfmm)))
  })
})

test_that("public LFMM and sNMF pass long paths after project preflight", {
  native_path_fixture(function(root, fixture) {
    geno <- native_path_at(root, 520L, "fixture.geno")
    parent <- dirname(geno)
    lf_input <- file.path(parent, "fixture.lfmm")
    env <- file.path(parent, "fixture.env")
    native_path_probe(c(geno, lf_input, env))
    stopifnot(file.copy(file.path(fixture, "tiny.geno.txt"), geno),
              file.copy(file.path(fixture, "tiny.lfmm.txt"), lf_input),
              file.copy(file.path(fixture, "tiny.env.txt"), env))
    values <- tools::md5sum(c(geno, lf_input, env))
    invisible(capture.output(lf <- suppressMessages(lfmm(lf_input, env, K = 0L,
      d = 1L, iterations = 12L, burnin = 6L, seed = 42L, project = "new"))))
    invisible(capture.output(sn <- snmf(geno, K = 2L, iterations = 30L, CPU = 1L,
                                       seed = 42L, project = "new")))
    expected <- file.path(parent, c("fixture_fixture.lfmm/K0/run1/fixture_r1_s1.0.dic",
                                    "fixture_fixture.lfmm/K0/run1/fixture_r1_s1.0.zscore",
                                    "fixture.snmf/K2/run1/fixture_r1.2.Q",
                                    "fixture.snmf/K2/run1/fixture_r1.2.G"))
    expect_true(all(nchar(expected, type = "bytes") > 512L))
    expect_true(all(file.info(expected)$size > 0L))
    expect_length(lf@runs, 1L)
    expect_length(sn@runs, 1L)
    expect_identical(tools::md5sum(c(geno, lf_input, env)), values)
  })
})

native_path_vcf <- function(path) {
  writeLines(c("##fileformat=VCFv4.2",
    "#CHROM\tPOS\tID\tREF\tALT\tQUAL\tFILTER\tINFO\tFORMAT\ta\tb",
    "1\t1\ts1\tA\tG\t.\tPASS\t.\tGT\t0/0\t0/1"), path)
}

native_path_inventory <- function(root) {
  sort(list.files(root, recursive = TRUE, all.files = TRUE,
                  include.dirs = TRUE, no.. = TRUE))
}

test_that("invalid output objects are refused before any converter or sNMF write", {
  native_path_fixture(function(root, fixture) {
    input <- file.path(root, "sample.vcf")
    geno <- file.path(root, "sample.geno")
    snp <- file.path(root, "sample.vcfsnp")
    removed <- file.path(root, "sample.removed")
    sn_input <- file.path(root, "tiny.geno")
    q <- file.path(root, "protected.Q")
    g <- file.path(root, "invalid.G")
    native_path_vcf(input)
    writeLines("keep SNP output", snp)
    writeLines("keep Q output", q)
    stopifnot(dir.create(removed), dir.create(g),
              file.copy(file.path(fixture, "tiny.geno.txt"), sn_input))
    keep <- c(input, snp, sn_input, q)
    before <- tools::md5sum(keep)
    inventory <- native_path_inventory(root)

    for (force in c(FALSE, TRUE))
      expect_error(vcf2geno(input, geno, force), "Invalid GENO or auxiliary")
    expect_error(.C("R_vcf2geno", input, geno, 0L, 0L, PACKAGE = "LEA"),
                 "Invalid GENO or auxiliary")
    expect_error(native_path_snmf(sn_input, q, g, mask = 0.1), "Invalid sNMF Q or G")
    expect_identical(tools::md5sum(keep), before)
    expect_false(any(file.exists(c(geno, file.path(root, "tiny_I.geno")))))
    expect_identical(native_path_inventory(root), inventory)

    converters <- c(vcf2geno = "vcf", vcf2lfmm = "vcf",
                    geno2lfmm = "geno", lfmm2geno = "lfmm",
                    ped2geno = "ped", ped2lfmm = "ped",
                    ancestrymap2geno = "ancestrymap", ancestrymap2lfmm = "ancestrymap")
    for (name in names(converters)) {
      stub <- file.path(root, paste0("stub.", converters[[name]]))
      writeLines("unused input", stub)
      expect_error(getExportedValue("LEA", name)(stub, g, force = FALSE),
                   "Invalid planned output path")
    }
    marker <- file.path(root, "existing.geno")
    writeLines("keep until forced", marker)
    expect_identical(vcf2geno(input, marker, force = FALSE), marker)
    expect_identical(readLines(marker), "keep until forced")
    expect_identical(vcf2geno(input, marker, force = TRUE), marker)
    expect_identical(readLines(marker), "01")
    if (.Platform$OS.type != "windows" &&
        file.symlink(marker, file.path(root, "link.geno"))) {
      link <- file.path(root, "link.geno")
      expect_error(vcf2geno(input, link, force = FALSE), "Invalid planned output")
      expect_error(vcf2geno(input, link, force = TRUE), "Invalid GENO or auxiliary")
      expect_identical(readLines(marker), "01")
    }
  })
})

test_that("native destinations honor ordinary filesystem identities", {
  native_path_fixture(function(root, fixture) {
    old <- setwd(root)
    on.exit(setwd(old))
    native_path_vcf("input.vcf")
    stopifnot(dir.create("child"),
              file.copy(file.path(fixture, "tiny.geno.txt"), "tiny.geno"))
    inventory <- native_path_inventory(root)
    hashes <- tools::md5sum(c("input.vcf", "tiny.geno"))
    for (alias in c("./input.vcf", file.path(root, "input.vcf"), "child/../input.vcf"))
      expect_error(vcf2geno("input.vcf", alias), "filenames must be distinct")
    for (alias in c("./result", file.path(root, "result"), "child/../result"))
      expect_error(native_path_snmf("tiny.geno", "result", alias, mask = 0.1),
                   "filenames must be distinct")
    if (.Platform$OS.type != "windows") {
      # Resolving .. after following the link must retain the OS's meaning.
      stopifnot(dir.create("child/nested"), file.symlink("child/nested", "deep-link"))
      expect_error(native_path_snmf("tiny.geno", "child/result", "deep-link/../result"),
                   "filenames must be distinct")
      expect_false(file.exists("child/result"))
      expect_false(file.exists("result"))
      unlink("deep-link")
      stopifnot(unlink("child/nested", recursive = TRUE) == 0L)
    }
    expect_identical(tools::md5sum(names(hashes)), hashes)
    expect_identical(native_path_inventory(root), inventory)

    writeLines("probe", "CaseProbe")
    sensitive <- !file.exists("caseprobe")
    message("Native case-sensitive filesystem: ", sensitive)
    expect_error(vcf2geno("input.vcf", "other.vcfsnp"), "filenames must be distinct")
    if (sensitive) {
      expect_identical(vcf2geno("input.vcf", "other.VCFSNP"), "other.VCFSNP")
      expect_identical(readLines("other.VCFSNP"), "01")
      expect_true(grepl("s1", readLines("other.vcfsnp"), fixed = TRUE))
    } else {
      expect_error(vcf2geno("input.vcf", "other.VCFSNP"), "filenames must be distinct")
      expect_false(file.exists("other.vcfsnp"))
    }
    expect_identical(tools::md5sum(names(hashes)), hashes)
  })
})

test_that("LFMM validates the full planned component boundary before publication", {
  native_path_fixture(function(root, fixture) {
    stem <- strrep("x", 241L)
    geno <- file.path(root, paste0(stem, ".lfmm"))
    env <- file.path(root, "e.env")
    metadata <- file.path(root, paste0(stem, "_e.lfmmProject"))
    leaf <- paste0(stem, "_r1_s1.0.zscore")
    expect_identical(nchar(basename(metadata), type = "bytes"), 255L)
    expect_identical(nchar(leaf, type = "bytes"), 256L)
    if (!file.create(metadata, showWarnings = FALSE))
      skip("Filesystem does not admit the 255-byte metadata fixture")
    unlink(metadata)
    if (file.create(file.path(root, leaf), showWarnings = FALSE))
      skip("Filesystem accepts the 256-byte leaf")
    stopifnot(file.copy(file.path(fixture, "tiny.lfmm.txt"), geno),
              file.copy(file.path(fixture, "tiny.env.txt"), env))
    before <- tools::md5sum(c(geno, env))
    inventory <- native_path_inventory(root)
    expect_error(lfmm(geno, env, K = 0, d = 1, seed = 42L,
                      iterations = 12L, burnin = 6L, project = "new"),
                 "Invalid planned output path")
    expect_identical(native_path_inventory(root), inventory)
    expect_identical(tools::md5sum(names(before)), before)

    # The .lfmmClass leaf is the longest name in the admissible plan.
    stem <- strrep("y", 237L)
    nearby <- file.path(root, paste0(stem, ".lfmm"))
    stopifnot(file.copy(geno, nearby))
    invisible(capture.output(lfmm(nearby, env, K = 0, d = 1, seed = 42L,
                                 iterations = 12L, burnin = 6L, project = "new")))
    run <- file.path(root, paste0(stem, "_e.lfmm"), "K0", "run1")
    expect_setequal(list.files(run), paste0(stem, "_r1_s1.0.",
                                           c("dic", "zscore", "lfmmClass")))
  })
})

test_that("thinly exercised native chains use complete paths and correct content", {
  native_path_fixture(function(root, fixture) {
    if (isTRUE(l10n_info()[["UTF-8"]])) {
      unicode <- file.path(root, "caf\u00e9 \u6f22")
      stopifnot(dir.create(unicode))
      root <- unicode
    }
    ped <- native_path_at(root, 550L, "fixture.ped")
    where <- dirname(ped)
    output <- function(leaf) file.path(where, leaf)
    writeLines(c("F A 0 0 1 1 A A C T", "F B 0 0 2 1 A C T T"), ped)
    expect_identical(ped2geno(ped, output("ped.geno")), output("ped.geno"))
    expect_identical(readLines(output("ped.geno")), c("21", "12"))
    expect_identical(ped2lfmm(ped, output("ped.lfmm")), output("ped.lfmm"))
    expect_equal(scan(output("ped.lfmm"), quiet = TRUE), c(2, 1, 1, 2))

    lf_input <- output("genotype.lfmm")
    geno <- output("genotype.geno")
    writeLines(c("2 0 1", "1 2 0"), lf_input)
    expect_identical(lfmm2geno(lf_input, geno), geno)
    expect_identical(readLines(geno), c("21", "02", "10"))
    eigen <- output("input.eigenvalues")
    tw <- output("output.tracywidom")
    writeLines(c("4", "3", "2", "1"), eigen)
    invisible(.C("R_tracyWidom", eigen, tw, PACKAGE = "LEA"))
    statistics <- read.table(tw, header = TRUE)
    expect_equal(statistics$eigenvalues, 4:1)
    expect_equal(statistics$percentage, c(0.4, 0.3, 0.2, 0.1))

    mask <- output("masked.geno")
    x <- c(2, 1, 0, 2, 1, 0)
    set.seed(42L)
    masked <- runif(length(x)) < 0.5
    expected <- replace(x, masked, 9)
    expect_identical(create.dataset(geno, mask, seed = 42L, percentage = 0.5), mask)
    expect_identical(readLines(mask), apply(matrix(expected, nrow = 3, byrow = TRUE),
                                            1, paste0, collapse = ""))
    q <- output("fit.Q")
    g <- output("fit.G")
    writeLines(rep("1", 2), q)
    writeLines(rep(c("0.25", "0.5", "0.25"), 3), g)
    loss <- -log(c(0.25, 0.5, 0.25)[x + 1])
    fit <- cross.entropy.estimation(geno, 1L, mask, q, g)
    expect_equal(fit$masked.ce, mean(loss[masked]))
    expect_equal(fit$all.ce, mean(loss[!masked]))
    expect_setequal(list.files(where), c("fixture.ped", "ped.geno", "ped.lfmm",
      "genotype.lfmm", "genotype.geno", "input.eigenvalues", "output.tracywidom",
      "masked.geno", "fit.Q", "fit.G"))
  })
})

test_that("composed VCF conversion validates its actual final destination first", {
  native_path_fixture(function(root, fixture) {
    input <- file.path(root, "sample.vcf")
    geno <- file.path(root, "sample.geno")
    output <- file.path(root, "sample.lfmm")
    snp <- file.path(root, "sample.vcfsnp")
    custom <- file.path(root, "custom.lfmm")
    native_path_vcf(input)
    writeLines("keep SNP output", snp)
    stopifnot(dir.create(output))
    hashes <- tools::md5sum(c(input, snp))
    inventory <- native_path_inventory(root)
    expect_error(vcf2lfmm(input), "Invalid planned output path")
    expect_error(vcf2lfmm(input, custom, force = FALSE), "Invalid planned output path")
    expect_identical(native_path_inventory(root), inventory)
    expect_identical(tools::md5sum(names(hashes)), hashes)
    expect_false(file.exists(geno))

    stopifnot(unlink(output, recursive = TRUE) == 0L)
    writeLines("keep explicit reuse", custom)
    expect_identical(vcf2lfmm(input, custom, force = FALSE), custom)
    expect_false(file.exists(geno))
    expect_identical(vcf2lfmm(input, custom, force = TRUE), output)
    expect_equal(scan(output, quiet = TRUE), c(0, 1))
    expect_identical(readLines(custom), "keep explicit reuse")
    writeLines("keep default reuse", geno)
    expect_identical(vcf2lfmm(input, force = FALSE), geno)
    expect_identical(readLines(geno), "keep default reuse")
    expect_identical(vcf2lfmm(input), output)
    expect_identical(readLines(geno), "01")
  })
})

test_that("PCA and sNMF validate scheduled files before creating project state", {
  native_path_fixture(function(root, fixture) {
    stem <- strrep("x", 243L)
    input <- file.path(root, paste0(stem, ".lfmm"))
    valid <- file.path(root, paste0(stem, ".eigenvalues"))
    invalid <- file.path(root, paste0(stem, ".eigenvectors"))
    if (!file.create(valid, showWarnings = FALSE))
      skip("Filesystem does not admit the 255-byte PCA leaf")
    unlink(valid)
    if (file.create(invalid, showWarnings = FALSE))
      skip("Filesystem accepts the 256-byte PCA leaf")
    stopifnot(file.copy(file.path(fixture, "tiny.lfmm.txt"), input))
    geno <- file.path(root, paste0(stem, ".geno"))
    stopifnot(file.copy(file.path(fixture, "tiny.geno.txt"), geno))
    expect_identical(nchar(basename(valid), type = "bytes"), 255L)
    expect_identical(nchar(basename(invalid), type = "bytes"), 256L)
    hashes <- tools::md5sum(c(input, geno))
    inventory <- native_path_inventory(root)
    expect_error(pca(input, K = 2L), "Invalid planned output path")
    # 243-byte stem still admits .snmfProject, but exceeds 255 with the run class suffix.
    expect_error(snmf(geno, K = 2L, iterations = 10L, seed = 42L,
                      project = "new"), "Invalid planned output path")
    expect_identical(native_path_inventory(root), inventory)
    expect_identical(tools::md5sum(names(hashes)), hashes)
    stem <- strrep("y", 242L)
    nearby <- file.path(root, paste0(stem, ".lfmm"))
    stopifnot(file.copy(input, nearby))
    invisible(capture.output(pca(nearby, K = 2L)))
    expect_setequal(list.files(file.path(root, paste0(stem, ".pca"))),
                    paste0(stem, c(".eigenvalues", ".eigenvectors", ".sdev", ".projections")))
    expect_true(file.exists(file.path(root, paste0(stem, ".pcaProject"))))
  })
})

test_that("project masking and prerequisite conversions protect the complete plan", {
  native_path_fixture(function(root, fixture) {
    input <- file.path(root, "sample.vcf")
    final <- file.path(root, "sample.geno")
    invalid <- file.path(root, "invalid.geno")
    auxiliary <- file.path(root, "sample.vcfsnp")
    q <- file.path(root, "held.Q")
    g <- file.path(root, "held.G")
    writeLines("keep auxiliary", auxiliary)
    stopifnot(dir.create(invalid), file.copy(file.path(fixture, "tiny.geno.txt"), g))
    native_path_vcf(input)
    hashes <- tools::md5sum(c(input, auxiliary, g))
    inventory <- native_path_inventory(root)
    expect_error(create.dataset(input, invalid, seed = 42L), "Invalid planned output path")
    expect_error(create.dataset(input, final, seed = 42L), "filenames must be distinct")
    expect_identical(native_path_inventory(root), inventory)
    expect_identical(tools::md5sum(names(hashes)), hashes)
    if (.Platform$OS.type != "windows" && file.link(auxiliary, q)) {
      inventory <- native_path_inventory(root)
      expect_error(cross.entropy.estimation(input, 1L, final, q, g),
                   "filenames must be distinct")
      expect_identical(native_path_inventory(root), inventory)
      expect_identical(tools::md5sum(names(hashes)), hashes)
    }
  })
})

test_that("imputation preflights its R output before prerequisite native conversion", {
  native_path_fixture(function(root, fixture) {
    input <- file.path(root, "sample.geno")
    lfmm <- file.path(root, "sample.lfmm")
    output <- paste0(lfmm, "_imputed.lfmm")
    stopifnot(dir.create(output))
    writeLines(c("92", "10"), input)
    writeLines(c("1", "1"), file.path(root, "fit.Q"))
    writeLines(rep(c("0.1", "0.2", "0.7"), 2L), file.path(root, "fit.G"))
    fit <- new("snmfClass", directory = "", Q.output.file = "fit.Q",
               G.output.file = "fit.G")
    project <- new("snmfProject", projDir = paste0(root, "/"), snmfDir = "",
                   K = 1L, L = 2L, runs = list(fit), creationTime = Sys.time())
    files <- native_path_inventory(root)
    hashes <- tools::md5sum(file.path(root, c("sample.geno", "fit.Q", "fit.G")))
    expect_error(impute(project, input, K = 1L), "Invalid planned output path")
    expect_identical(native_path_inventory(root), files)
    expect_identical(tools::md5sum(names(hashes)), hashes)
    expect_false(file.exists(lfmm))
    stopifnot(unlink(output, recursive = TRUE) == 0L)
    invisible(capture.output(impute(project, input, K = 1L)))
    expect_equal(scan(output, quiet = TRUE), c(2, 1, 2, 0))
  })
})

test_that("cross-entropy uses the checked ancillary paths for conversion and native reads", {
  native_path_fixture(function(root, fixture) {
    home <- file.path(root, "home")
    work <- file.path(root, "work")
    stopifnot(dir.create(home), dir.create(work))
    native_path_vcf(file.path(work, "tilde.vcf"))
    native_path_vcf(file.path(work, "ordinary.vcf"))
    native_path_vcf(file.path(work, "collision.vcf"))
    writeLines("91", file.path(home, "masked.geno"))
    writeLines(c("1", "1"), file.path(home, "fit.Q"))
    writeLines(c("0.25", "0.5", "0.25"), file.path(home, "fit.G"))
    writeLines("keep sidecar", file.path(work, "collision.vcfsnp"))
    linked <- file.link(file.path(work, "collision.vcfsnp"), file.path(home, "held.Q"))

    check <- function(root, lea.lib, linked) {
      library(LEA, lib.loc = lea.lib)
      stopifnot(identical(normalizePath(find.package("LEA")),
                          normalizePath(file.path(lea.lib, "LEA"))))
      stopifnot(identical(normalizePath(path.expand("~")),
                          normalizePath(file.path(root, "home"))))
      setwd(file.path(root, "work"))
      stopifnot(!file.exists("./~"), !file.exists("tilde.geno"))
      ancillary <- c("masked.geno", "fit.Q", "fit.G")
      home.paths <- file.path(root, "home", ancillary)
      protected <- c("tilde.vcf", "ordinary.vcf", "collision.vcf", home.paths)
      hashes <- tools::md5sum(protected)
      inventory <- function() sort(list.files(all.files = TRUE, no.. = TRUE))
      before <- inventory()
      fit <- function(input, files) {
        cross.entropy.estimation(input, 1L, files[1L], files[2L], files[3L])
      }

      result <- fit("tilde.vcf", paste0("~/", ancillary))
      ordinary <- fit("ordinary.vcf", file.path("..", "home", ancillary))
      stopifnot(identical(result, ordinary))
      stopifnot(isTRUE(all.equal(result, list(masked.ce = log(4), all.ce = log(2)))))
      expected <- c(before, paste0("tilde", c(".geno", ".vcfsnp", ".removed")),
                    paste0("ordinary", c(".geno", ".vcfsnp", ".removed")))
      stopifnot(identical(inventory(), sort(expected)),
                identical(readLines("tilde.geno"), "01"))
      stopifnot(identical(fit("tilde.geno", paste0("~/", ancillary)), ordinary),
                identical(fit("tilde.vcf", paste0("~/", ancillary)), ordinary),
                identical(inventory(), sort(expected)),
                identical(tools::md5sum(protected), hashes))
      cat("S10A passed\n")

      if (linked) {
        protected <- c(protected, "collision.vcfsnp", file.path(root, "home", "held.Q"))
        hashes <- tools::md5sum(protected)
        before <- inventory()
        failure <- tryCatch({
          fit("collision.vcf", c("~/masked.geno", "~/held.Q", "~/fit.G"))
          NA_character_
        }, error = conditionMessage)
        stopifnot(grepl("filenames must be distinct", failure, fixed = TRUE),
                  identical(tools::md5sum(protected), hashes),
                  identical(inventory(), before),
                  !any(file.exists(c("collision.geno", "collision.removed"))))
        cat("S10B passed\n")
      }
    }

    script <- file.path(root, "check.R")
    writeLines(c("check <-", deparse(check),
                 "args <- commandArgs(TRUE)",
                 "check(args[[1L]], args[[2L]], as.logical(args[[3L]]))"), script)
    previous <- Sys.getenv(c("HOME", "R_USER"), unset = NA_character_)
    on.exit({
      Sys.unsetenv(names(previous)[is.na(previous)])
      do.call(Sys.setenv, as.list(previous[!is.na(previous)]))
    }, add = TRUE)
    Sys.setenv(HOME = home, R_USER = home)
    rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
    args <- c("--vanilla", script, root, dirname(find.package("LEA")), as.character(linked))
    log <- suppressWarnings(system2(rscript, shQuote(args), stdout = TRUE, stderr = TRUE,
                                    timeout = 60))
    expect_null(attr(log, "status"), info = paste(log, collapse = "\n"))
    expect_true("S10A passed" %in% log, info = paste(log, collapse = "\n"))
    if (!linked)
      skip("Filesystem does not support the protected-sidecar hard-link fixture")
    expect_true("S10B passed" %in% log, info = paste(log, collapse = "\n"))
  })
})
