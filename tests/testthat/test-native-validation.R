test_that("native conversions preserve ordinary record formats and modes", {
  native_validation_dir(function(root) {
    geno <- file.path(root, "matrix.geno")
    lfmm <- file.path(root, "matrix.lfmm")
    ped <- file.path(root, "matrix.ped")
    output <- file.path(root, "output.geno")
    neighbor <- file.path(root, "a-lea-output-0")
    writeLines("occupied neighbor", neighbor)
    neighbor_hash <- tools::md5sum(neighbor)
    writeBin(charToRaw("019\r\n120"), geno)
    geno2lfmm(geno, lfmm)
    expect_identical(readLines(lfmm), c("0 1", "1 2", "9 0"))

    writeLines(c("0.5\t1e0", "2 9", "-9 +0"), lfmm)
    lfmm2geno(lfmm, output)
    expect_identical(readLines(output), c("02-9", "190"))
    writeBin(charToRaw("F A 0 0 1 1 A A C T\r\nF B 0 0 2 1 A C T T"), ped)
    replace <- Sys.info()[["sysname"]] %in% c("Darwin", "Linux")
    if (replace) {
      Sys.chmod(output, "0600", use_umask = FALSE)
    } else {
      stopifnot(file.remove(output))
    }
    ped2geno(ped, output)
    expect_identical(readLines(output), c("21", "12"))
    expect_identical(tools::md5sum(neighbor), neighbor_hash)
    expect_setequal(list.files(root, all.files = TRUE, no.. = TRUE),
                    c("matrix.geno", "matrix.lfmm", "matrix.ped",
                      "output.geno", "a-lea-output-0"))
    if (replace)
      expect_identical(as.integer(file.info(output)$mode), 384L)
  })
})

test_that("native PCA reconstructs the covariance with new destinations", {
  native_validation_dir(function(root) {
    geno <- file.path(root, "matrix.geno")
    lfmm <- file.path(root, "matrix.lfmm")
    writeLines(c("012", "120", "201", "001"), geno)
    geno2lfmm(geno, lfmm)
    outputs <- file.path(root, c("result.eva", "result.eve", "result.sdev", "result.x"))
    result <- mp33_native_pca(lfmm, outputs)
    expect_identical(result$k, 3L)
    d <- cbind(c(0, 1, 2), c(1, 2, 0), c(2, 0, 1), c(0, 0, 1))
    basis <- as.matrix(read.table(outputs[2L]))
    values <- scan(outputs[1L], quiet = TRUE)
    expect_equal(tcrossprod(sweep(basis, 2, sqrt(values), "*")), tcrossprod(d),
                 tolerance = 2e-05)
  })
})

test_that("cross-entropy and masking preserve their independent success oracles", {
  native_validation_dir(function(root) {
    g <- file.path(root, "data.geno")
    m <- file.path(root, "mask.geno")
    q <- file.path(root, "fit.Q")
    f <- file.path(root, "fit.G")
    writeLines("01", g)
    writeLines(c("1", "1"), q)
    writeLines(c("0.25", "0.5", "0.25"), f)
    writeLines("91", m)
    fit <- cross.entropy.estimation(g, 1L, m, q, f)
    expect_equal(fit$masked.ce, log(4))
    expect_equal(fit$all.ce, log(2))
    if (!Sys.info()[["sysname"]] %in% c("Darwin", "Linux"))
      m <- file.path(root, "new-mask.geno")
    set.seed(42L)
    draws <- runif(2L)
    after <- .Random.seed
    set.seed(42L)
    invisible(.C("R_createDataSet", g, 42L, 0.5, m, PACKAGE = "LEA"))
    expect_identical(readLines(m), paste(ifelse(draws < 0.5, "9", c("0", "1")),
                                       collapse = ""))
    expect_identical(.Random.seed, after)
  })
})

test_that("packed GENO word boundaries agree with a dense K=1 reference", {
  native_validation_dir(function(root) {
    # Two categories with 31/32/33 and 15/16/17 loci cover the logical word
    # widths in the 64- and 32-bit packing branches.
    for (loci in c(15L, 16L, 17L, 31L, 32L, 33L)) {
      d <- cbind(seq_len(loci) %% 2L, integer(loci), rep(1L, loci))
      file <- file.path(root, paste0("input", loci, ".geno"))
      q <- file.path(root, paste0("fit", loci, ".Q"))
      g <- file.path(root, paste0("fit", loci, ".G"))
      writeLines(apply(d, 1L, paste0, collapse = ""), file)
      result <- mp33_native_snmf(file, q, g, ploidy = 1L)
      expect_identical(result$loci, loci)
      expect_equal(scan(q, quiet = TRUE), rep(1, 3))
      dense <- as.vector(rbind(rowMeans(d == 0L), rowMeans(d == 1L)))
      expect_equal(scan(g, quiet = TRUE), dense, tolerance = 2e-06)
    }
  })
})
