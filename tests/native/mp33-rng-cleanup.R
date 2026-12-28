# Requires the MP3.3 injection authorization and an isolated installed candidate.
test_that("a failed RNG save preserves the first status and prior outputs", {
  native_validation_dir(function(root) {
    input <- file.path(root, "regular.geno")
    previous <- file.path(root, "previous.geno")
    writeLines("01", input)
    writeLines("previous output", previous)
    keep <- tools::md5sum(previous)
    mask <- if (Sys.info()[["sysname"]] %in% c("Darwin", "Linux"))
      previous else file.path(root, "new-mask.geno")
    q <- file.path(root, "fit.Q")
    g <- file.path(root, "fit.G")
    missing <- file.path(root, "missing.geno")
    writeLines(c("01", "99"), missing)
    set.seed(42L)
    with_locked_seed <- function(code) {
      # Keep an alias so that modern R cannot reuse an unshared vector
      # in place and bypass the locked binding during PutRNGstate.
      retained <- .GlobalEnv$.Random.seed
      lockBinding(".Random.seed", .GlobalEnv)
      on.exit(unlockBinding(".Random.seed", .GlobalEnv))
      force(code)
      stopifnot(identical(retained, .GlobalEnv$.Random.seed))
    }
    # Lock only after seeding. Reading the seed succeeds; writing it fails.
    with_locked_seed(expect_error(
      .C("R_createDataSet", input, 42L, 0.5, mask, PACKAGE = "LEA"),
      "RNG finalization failed during save RNG state"
    ))
    expect_identical(tools::md5sum(previous), keep)
    with_locked_seed(expect_error(
      mp33_native_snmf(missing, q, g),
      "without an observed genotype.*secondary cleanup error.*save RNG state"
    ))
    expect_false(any(file.exists(c(q, g))))
    expect_setequal(list.files(root, all.files = TRUE, no.. = TRUE),
                    c("regular.geno", "previous.geno", "missing.geno"))
  })
})
