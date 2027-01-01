phase <- commandArgs(TRUE)[[1L]]
v <- R.version
print(v)
stopifnot(identical(as.character(getRversion()), "4.5.0"),
          identical(v$status, ""), identical(v$arch, "x86_64"),
          identical(v$os, "linux-gnu"),
          identical(v$version.string, "R version 4.5.0 (2025-04-11)"),
          identical(normalizePath(R.home()), normalizePath(system2("R", "RHOME", stdout=TRUE))),
          startsWith(normalizePath(R.home()), "/opt/R/4.5.0/"))
print(.libPaths())
if (phase == "version") quit(status = 0L)
stopifnot(phase %in% c("load", "rng"))
library(LEA)
loadNamespace("zip")
print(sessionInfo())
for (pkg in c("LEA", "zip")) {
    path <- normalizePath(getNamespaceInfo(asNamespace(pkg), "path"))
    dll <- getLoadedDLLs()[[pkg]]
    print(dll)
    stopifnot(identical(path, normalizePath(file.path("lib", pkg))),
              startsWith(normalizePath(dll[["path"]]), paste0(path, "/libs/")),
              identical(as.character(getNamespaceVersion(pkg)),
                        if (pkg == "LEA") "3.27.2" else "3.0.2"))
}
stopifnot(packageDescription("LEA")$Built |> startsWith("R 4.5.0;"),
          packageDescription("zip")$Built |> startsWith("R 4.5.0;"))
expected <- c(R_ancestrymap2geno=4L, R_ancestrymap2lfmm=4L, R_lfmm2geno=4L,
              R_geno2lfmm=4L, R_vcf2geno=4L, R_ped2geno=4L, R_ped2lfmm=4L,
              R_createDataSet=4L, R_crossEntropy=8L, R_LFMM=19L,
              R_pca=10L, R_sNMF=17L, R_tracyWidom=2L)
actual <- vapply(getDLLRegisteredRoutines("LEA")$.C, function(x) x$numParameters, integer(1))
print(actual)
stopifnot(!getLoadedDLLs()[["LEA"]][["dynamicLookup"]],
          length(actual) == 13L, identical(actual[names(expected)], expected))
calls <- getDLLRegisteredRoutines("LEA")$.Call
arity <- vapply(calls, function(x) x$numParameters, integer(1))
print(arity)
private <- c(lea_validate_planned_paths=1L, lea_project_path=4L)
stopifnot(length(arity) == 2L, identical(arity[names(private)], private))
for (symbol in names(private)) {
    binding <- get(paste0("R_", symbol), envir = asNamespace("LEA"), inherits = FALSE)
    stopifnot(inherits(binding, "CallRoutine"),
              identical(binding$name, symbol),
              identical(binding$dll[["path"]], getLoadedDLLs()[["LEA"]][["path"]]),
              identical(binding$numParameters, private[[symbol]]))
}
if (phase == "rng") {
    library(testthat)
    before <- getwd()
    scratch <- function() list.files(tempdir(), "^lea-native-seed-")
    initial <- scratch()
    x <- test_file("source/tests/testthat/test-native-seed-interface.R",
                   reporter = "summary", stop_on_failure = TRUE)
    tab <- as.data.frame(x)
    print(tab[, c("test", "passed", "failed", "skipped", "error", "warning")])
    stopifnot(nrow(tab) == 9L, all(tab$passed > 0L),
              !any(tab$skipped | tab$error | tab$failed > 0L | tab$warning > 0L),
              identical(getwd(), before), identical(initial, scratch()))
}
