args <- commandArgs(TRUE)
stopifnot(getRversion()=="4.6.2", length(args)>=3)
library(LEA)
stopifnot(as.character(packageVersion("LEA"))=="3.27.2")
print(sessionInfo())
print(extSoftVersion())
print(packageVersion("zip"))
src <- args[2]
out <- normalizePath(args[3],mustWork=TRUE)
fixture <- function(file,name) {
    for(expr in parse(file.path(src,"tests","testthat",file))) {
        if(is.call(expr) && identical(expr[[1]],as.name("<-")) &&
           identical(expr[[2]],as.name(name)) && identical(expr[[3]][[1]],as.name("function")))
            return(eval(expr[[3]],globalenv()))
    }
    stop(name)
}
if(args[1]=="acces") {
    root <- normalizePath(args[4],mustWork=TRUE)
    d <- tempfile("RU02-",tmpdir=root)
    stopifnot(dir.create(d,mode="0700"))
    print(d)
    if(length(args)>=5 && args[5]=="control") {
        status <- tryCatch(if(.Platform$OS.type=="windows")
            system2("powershell.exe",c("-NoProfile","-NonInteractive","-File","admission.ps1",shQuote(d))) else
            system2("python3",c("admission.py",shQuote(d))),error=function(e) 1L)
        if(!identical(status,0L)) {message("BLOCKED control");quit(status=3)}
    }
    print(file.info(d)[,c("isdir","mode")])
    print(file.access(d,c(2)))
    print(tryCatch(LEA:::projectPath("check",d),error=conditionMessage))
    print(d)
} else if(args[1]=="spectre") {
    make <- fixture("test-adaptive-space-predict-numerics.R","b1_fixture")
    b <- matrix(c(1,-1+2^-20),1)
    C <- crossprod(b)
    print(C,digits=17)
    print(make(C,diag(2))$gea$eigenvalues,digits=17)
} else if(args[1]=="trace") {
    d <- fixture("test-genetic-offset.R","go_raw")()
    for(tag in c("original","inverse")) {
        y <- d$Y
        if(tag=="inverse") y[,c(1,3,6)] <- 2-y[,c(1,3,6)]
        z <- genetic.offset(y,d$X,pred.env=d$future,K=1)
        saveRDS(z,file.path(out,paste0(tag,".rds")))
        print(z$offset,digits=17)
        print(z$mean.offset,digits=17)
        f <- LEA:::.adaptive_projection_sum_products
        # Observer les arguments lors d'une seconde évaluation locale de la fonction appelante.
        g <- get("genetic.offset",asNamespace("LEA"))
        e <- new.env(parent=environment(g))
        e$.adaptive_projection_sum_products <- function(x,y,label,shift=0L) {
            v <- f(x,y,label,shift)
            if(label %in% c("Displacement spectral trace","Displacement independent trace")) {
                stopifnot(shift==0, length(x)==length(y))
                key <- if(label=="Displacement spectral trace") "trace.rounding" else "quadratic.trace"
                stopifnot(identical(v,z$diagnostics[[key]]))
                writeLines(c(sprintf("%a",c(v$value,v$error.log2,v$relative.log2)),
                             sprintf("%a %a",x,y)),file.path(out,paste(tag,key,"hex",sep=".")))
            }
            v
        }
        spectrum <- get(".genetic_offset_spectrum",asNamespace("LEA"))
        e$.genetic_offset_spectrum <- function(H,Cb,tol,offsets) {
            writeLines(sprintf("%a",c(Cb,H,offsets)),file.path(out,paste0(tag,".science")))
            environment(spectrum) <- e
            spectrum(H,Cb,tol,offsets)
        }
        environment(g) <- e
        stopifnot(identical(z,g(y,d$X,pred.env=d$future,K=1)))
    }
} else stop("mode")
