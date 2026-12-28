# Select exactly one authorized MP3.3 run against an isolated installed candidate.
args <- commandArgs(trailingOnly = TRUE)
modes <- c("ordinary", "defensive", "rng-injection")
if (length(args) != 3L || !args[1L] %in% modes)
  stop("Usage: run-native-checks.R ordinary|defensive|rng-injection SOURCE LIBRARY")

mode <- args[1L]
mp33_source <- normalizePath(args[2L], winslash = "/", mustWork = TRUE)
library_root <- normalizePath(args[3L], winslash = "/", mustWork = TRUE)
package_dir <- normalizePath(file.path(library_root, "LEA"), winslash = "/", mustWork = TRUE)
library("LEA", lib.loc = library_root)
loaded <- normalizePath(getNamespaceInfo(asNamespace("LEA"), "path"),
                        winslash = "/", mustWork = TRUE)
if (!identical(loaded, package_dir))
  stop("LEA was not loaded from the supplied isolated library")

library("testthat")
helpers <- file.path(mp33_source, "tests", "testthat", "helper-native-validation.R")
test_env <- new.env(parent = globalenv())
test_env$mp33_source <- mp33_source
sys.source(helpers, envir = test_env)
paths <- switch(mode,
  ordinary = file.path(mp33_source, "tests", "testthat",
                       c("test-native-validation.R", "test-native-seed-interface.R")),
  defensive = file.path(mp33_source, "tests", "native", "mp33-defensive.R"),
  `rng-injection` = file.path(mp33_source, "tests", "native", "mp33-rng-cleanup.R")
)
cat("MP3.3 mode", mode, "\nSource", mp33_source, "\nLibrary", loaded, "\n")
for (path in paths)
  testthat::test_file(path, env = test_env, stop_on_failure = TRUE)
