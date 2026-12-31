library(LEA)
print(sessionInfo())
stopifnot(as.character(packageVersion("LEA"))=="3.27.2",
          as.character(packageVersion("zip"))=="3.0.2",
          identical(normalizePath(dirname(find.package("LEA"))),normalizePath("lib")))
symbols <- names(getDLLRegisteredRoutines("LEA")$.C)
print(symbols)
stopifnot(all(c("R_createDataSet","R_tracyWidom","R_vcf2geno") %in% symbols))
