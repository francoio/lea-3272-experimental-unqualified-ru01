native_validation_dir <- function(run) {
  work <- tempfile("lea-native-validation-")
  stopifnot(dir.create(work))
  had_seed <- exists(".Random.seed", .GlobalEnv, inherits = FALSE)
  if (had_seed)
    seed <- get(".Random.seed", .GlobalEnv, inherits = FALSE)
  on.exit({
    unlink(work, recursive = TRUE)
    if (had_seed)
      assign(".Random.seed", seed, .GlobalEnv)
    else if (exists(".Random.seed", .GlobalEnv, inherits = FALSE))
      rm(".Random.seed", envir = .GlobalEnv)
  })
  run(normalizePath(work, winslash = "/", mustWork = TRUE))
}

mp33_native_pca <- function(input, outputs, k = 0L) {
  .C("R_pca", input, outputs[1L], outputs[2L], outputs[3L], outputs[4L],
     n = 0L, loci = 0L, k = k, 0L, 0L, PACKAGE = "LEA")
}

mp33_native_snmf <- function(input, q, g, k = 1L, cpu = 1L, ploidy = 2L,
                            percentage = 0, initial_q = "", subset = 0L) {
  .C("R_sNMF", input, k, 10, 0.0001, percentage, 30L, 42L, ploidy, cpu,
     initial_q, q, g, subset, double(1), double(1), n = 0L, loci = 0L,
     PACKAGE = "LEA")
}
