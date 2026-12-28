lib <- normalizePath("lib",winslash="/",mustWork=TRUE)
requested <- Sys.getenv("R_LIBS_USER")
print(c(requested=requested,expected=lib,default=find.package("LEA",quiet=TRUE)))
stopifnot(nzchar(requested),!isNamespaceLoaded("LEA"))
library(LEA,lib.loc=lib)
id <- LEA:::projectIdentity
location <- find.package("LEA",lib.loc=lib)
loaded <- getNamespaceInfo(asNamespace("LEA"),"path")
dll <- getLoadedDLLs()[["LEA"]][["path"]]
print(c(location=location,loaded=loaded,dll=dll))
stopifnot(as.character(packageVersion("LEA",lib.loc=lib))=="3.27.2",
          identical(id(requested),id(lib)),identical(id(dirname(location)),id(lib)),
          identical(id(location),id(loaded)),identical(id(location),id(file.path(lib,"LEA"))),
          identical(id(dll),id(file.path(location,"libs","LEA.dll"))))
