a <- commandArgs(TRUE)
.libPaths(c(a[1],.Library),include.site=FALSE)
if(a[2]=="zip") stopifnot(as.character(packageVersion("cli",lib.loc=a[1]))==a[4],
                           dir.exists(file.path(a[1],"cli","include")))
if(a[2] %in% c("C","D")) stopifnot(as.character(packageVersion("zip",lib.loc=a[1]))=="3.0.2")
install.packages(a[3],repos=NULL,type="source",lib=a[1],dependencies=FALSE,
                 INSTALL_opts="--no-multiarch")
pkg <- if(a[2] %in% c("cli","zip")) a[2] else "LEA"
stopifnot(file.exists(file.path(a[1],pkg,"DESCRIPTION")))
