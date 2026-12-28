# Run explicitly with the reviewed candidate library and the MP3.3 defensive launcher.

test_that("invalid records preserve pre-existing converter results", {
  native_validation_dir(function(root) {
    geno <- file.path(root, "matrix.geno")
    lfmm <- file.path(root, "matrix.lfmm")
    ped <- file.path(root, "matrix.ped")
    output <- file.path(root, "output.geno")
    writeLines("previous output", output)
    protected <- tools::md5sum(output)
    for (records in list(c("1 2", "0"), c("1 2", "0 1 2"), c("1 2", "0 2x"),
                         c("1 2", "1e90 0"))) {
      writeLines(records, lfmm)
      expect_error(lfmm2geno(lfmm, output), "record width|numeric field|integer field")
      expect_identical(tools::md5sum(output), protected)
    }

    for (record in c("F A 0 0 1 1 A", "F A 0 0 1 1 AA T")) {
      writeLines(record, ped)
      expect_error(ped2geno(ped, output), "PED")
      expect_identical(tools::md5sum(output), protected)
    }
    writeLines(c("019", "1x0"), geno)
    expect_error(geno2lfmm(geno, lfmm), "GENO value")
    expect_setequal(list.files(root, all.files = TRUE, no.. = TRUE),
                    c("matrix.geno", "matrix.lfmm", "matrix.ped", "output.geno"))
  })
})

test_that("occupied PCA and sNMF destinations are refused before writes or RNG", {
  native_validation_dir(function(root) {
    geno <- file.path(root, "matrix.geno")
    lfmm <- file.path(root, "matrix.lfmm")
    writeLines(c("012", "120", "201", "001"), geno)
    geno2lfmm(geno, lfmm)
    outputs <- file.path(root, c("result.eva", "result.eve", "result.sdev", "result.x"))
    writeLines("keep the last file", outputs[4L])
    keep <- tools::md5sum(outputs[4L])
    expect_error(mp33_native_pca(lfmm, outputs), "already occupied")
    expect_false(any(file.exists(outputs[1:3])))
    expect_identical(tools::md5sum(outputs[4L]), keep)
    q <- file.path(root, "fit.Q")
    g <- file.path(root, "fit.G")
    writeLines("keep G", g)
    keep <- tools::md5sum(g)
    set.seed(42L)
    seed <- .Random.seed
    expect_error(mp33_native_snmf(geno, q, g, percentage = 0.1), "already occupied")
    expect_identical(.Random.seed, seed)
    expect_identical(tools::md5sum(g), keep)
    expect_false(any(file.exists(c(q, file.path(root, "matrix_I.geno")))))
  })
})

test_that("invalid entropy records and mask percentages are refused", {
  native_validation_dir(function(root) {
    g <- file.path(root, "data.geno")
    m <- file.path(root, "mask.geno")
    q <- file.path(root, "fit.Q")
    f <- file.path(root, "fit.G")
    writeLines("01", g)
    writeLines(c("1", "1"), q)
    writeLines(c("0.25", "0.5", "0.25"), f)
    writeBin(charToRaw("91\n01"), m)
    expect_error(cross.entropy.estimation(g, 1L, m, q, f), "extra cross-entropy")
    writeLines("90", m)
    expect_error(cross.entropy.estimation(g, 1L, m, q, f), "mask changes")
    writeLines("91", m)
    writeBin(charToRaw("0.25\n0.5\n0.25\n1"), f)
    expect_error(cross.entropy.estimation(g, 1L, m, q, f), "extra matrix record")

    set.seed(23L)
    before <- .Random.seed
    expect_error(create.dataset(g, m, seed = 42L, percentage = 2), "percentage")
    expect_identical(.Random.seed, before)
  })
})

test_that("LFMM worker restrictions and invalid sNMF requests precede public effects", {
  skip_on_os("windows")
  native_validation_dir(function(root) {
    fixture <- file.path(mp33_source, "tests", "testthat", "fixtures", "native-seed")
    geno <- file.path(root, "sample.geno")
    lfmm_file <- file.path(root, "sample.lfmm")
    env <- file.path(root, "sample.env")
    stopifnot(file.copy(file.path(fixture, "tiny.geno.txt"), geno),
              file.copy(file.path(fixture, "tiny.lfmm.txt"), lfmm_file),
              file.copy(file.path(fixture, "tiny.env.txt"), env))
    before <- sort(list.files(root, all.files = TRUE, no.. = TRUE))
    set.seed(19L)
    seed <- .Random.seed
    expect_error(snmf(geno, K = 2L, CPU = 2L, project = "new", repetitions = 0L),
                 "Invalid sNMF fit or repetition arguments.", fixed = TRUE)
    expect_error(lfmm(lfmm_file, env, K = 1L, CPU = 2L, project = "new"),
                 "Parallel LFMM is unavailable in LEA 3.27.2 for K > 0. Use CPU = 1.", fixed = TRUE)
    expect_error(mp33_native_snmf(geno, file.path(root, "out.Q"),
                                  file.path(root, "out.G"), k = 0L, cpu = 2L),
                 "Invalid sNMF dimensions or fit parameters.", fixed = TRUE)
    expect_identical(sort(list.files(root, all.files = TRUE, no.. = TRUE)), before)
    expect_identical(.Random.seed, seed)
  })
})

test_that("unusable spectra and incomplete GENO cannot publish native results", {
  native_validation_dir(function(root) {
    eig <- file.path(root, "all-zero.eigenvalues")
    tw <- file.path(root, "result.tracywidom")
    writeLines(c("0", "0"), eig)
    expect_error(.C("R_tracyWidom", eig, tw, PACKAGE = "LEA"),
                 "empty Tracy-Widom spectrum")
    expect_false(file.exists(tw))

    input <- file.path(root, "missing.geno")
    q <- file.path(root, "fit.Q")
    g <- file.path(root, "fit.G")
    writeLines(c("012", "999"), input)
    expect_error(mp33_native_snmf(input, q, g), "without an observed genotype")
    expect_false(any(file.exists(c(q, g))))
  })
})

test_that("a singular sNMF inverse fails before exposing Q or G", {
  native_validation_dir(function(root) {
    input <- file.path(root, "regular.geno")
    initial <- file.path(root, "initial.Q")
    q <- file.path(root, "fit.Q")
    g <- file.path(root, "fit.G")
    writeLines(c("01", "12", "20"), input)
    writeLines(c("1 0 0", "0 1 0"), initial)
    expect_error(mp33_native_snmf(input, q, g, k = 3L, initial_q = initial),
                 "LAPACK dgetrf")
    expect_false(any(file.exists(c(q, g))))
  })
})

test_that("single-file replacement respects existing write permissions", {
  skip_on_os("windows")
  native_validation_dir(function(root) {
    input <- file.path(root, "valid.lfmm")
    output <- file.path(root, "protected.geno")
    writeLines(c("0 1", "1 2"), input)
    writeLines("keep", output)
    expect_true(Sys.chmod(output, "0400", use_umask = FALSE))
    if (file.access(output, 2L) == 0L)
      skip("Effective account can write a mode 0400 file")
    keep <- tools::md5sum(output)
    expect_error(lfmm2geno(input, output), "prepare output replacement")
    expect_identical(tools::md5sum(output), keep)
    expect_identical(as.integer(file.info(output)$mode), 256L)
    expect_setequal(list.files(root, all.files = TRUE, no.. = TRUE),
                    c("valid.lfmm", "protected.geno"))
  })
})
