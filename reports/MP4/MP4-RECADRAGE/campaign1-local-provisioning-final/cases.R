args <- commandArgs(TRUE)
lib <- normalizePath(args[1], mustWork=TRUE)
.libPaths(c(lib,.Library),include.site=FALSE)
stopifnot(.Platform$OS.type=="windows",as.character(getRversion())=="4.6.2",
          R.version$crt=="ucrt", R.version$arch==args[2])
library(LEA,lib.loc=lib)
stopifnot(as.character(packageVersion("LEA"))==args[3])
dll <- normalizePath(getLoadedDLLs()[["LEA"]][["path"]],mustWork=TRUE)
stopifnot(startsWith(dll,paste0(lib,"\\")))
writeLines(c(dll,as.character(Sys.getpid()),normalizePath(R.home())),paste0(args[4],".tmp"))
stopifnot(file.rename(paste0(args[4],".tmp"),args[4]))
tick <- function() unname(proc.time()[["elapsed"]])
origin <- tick()
while(!file.exists(args[12]) && tick()-origin<20) Sys.sleep(.1)
stopifnot(file.exists(args[12]))
origin <- tick()
remaining <- as.numeric(readLines(args[12],n=1))
mode <- args[5]
setwd(args[6])
if(mode=="admit") quit(save="no",status=0)
limit <- origin+remaining-1
reserve <- function(n) stopifnot(tick()+n < limit)
record <- function(x) cat(x,"\n",file=args[8],append=TRUE)
if(mode=="G"){
 writeBin(charToRaw("019\r\n120"),"matrix.geno")
 input <- tools::md5sum("matrix.geno")
 for(i in 1:2){
  reserve(30)
  if(i==2){
   writeLines(rep("2 2",3),"matrix.lfmm")
   old <- tools::md5sum("matrix.lfmm")
  }
  record(paste("G",i,"BEGIN"))
  ans <- tryCatch(LEA::geno2lfmm("matrix.geno","matrix.lfmm",force=TRUE),error=identity)
  stopifnot(identical(input,tools::md5sum("matrix.geno")))
  if(inherits(ans,"error")){
   preserved <- i==2 && identical(old,tools::md5sum("matrix.lfmm"))
   expected <- i==2 && args[3]=="3.27.2" && grepl("prepare output replacement (cannot guarantee access rights, use a new destination)",conditionMessage(ans),fixed=TRUE)
   record(paste("G",i,if(!preserved) "INDETERMINE" else if(expected) "REFUS_ATTENDU" else "AUTRE_ERREUR",conditionMessage(ans)))
   stopifnot(expected,preserved)
   stopifnot(i==2,args[3]=="3.27.2",identical(old,tools::md5sum("matrix.lfmm")))
  } else stopifnot(identical(ans,"matrix.lfmm"),identical(readLines(ans),c("0 1","1 2","9 0")))
  if(!inherits(ans,"error")) record(paste("G",i,if(i==2) "RECALCULE" else "NEUF"))
  record(paste("G",i,"END"))
 }
} else {
 stopifnot(mode %in% c("S","new","continue"))
 inventory <- function(){
  x <- sort(list.files(".",recursive=TRUE,all.files=TRUE,include.dirs=TRUE,no..=TRUE))
  stopifnot(length(x)<=512)
  meta <- file.info(x)
  stopifnot(!anyNA(meta$isdir))
  data.frame(path=x,time=meta$mtime,size=meta$size,hash=unname(tools::md5sum(x[!meta$isdir])[match(x,x[!meta$isdir])]))
 }
 for(step in c("new","continue")){
  reserve(60)
  if(step=="continue") stopifnot(identical(previous,inventory()))
  record(paste(step,"BEGIN"))
  result <- tryCatch(if(step=="new")
   LEA::snmf("tiny.geno",K=2L,seed=42L,iterations=80L,CPU=1L,entropy=TRUE,project="new")
  else LEA::snmf("tiny.geno",K=2L,seed=43L,iterations=80L,CPU=1L,entropy=FALSE,project="continue",repetitions=1L),error=identity)
  if(inherits(result,"error")){
   if(step=="continue"){
    after <- inventory()
    write.csv(after,paste0(args[8],".refusal.csv"))
    stopifnot(identical(previous,after))
   }
   record(paste(step,"REFUS",conditionMessage(result)))
   break
  }
  n <- if(step=="new") 1L else 2L
  stems <- paste0("K2/run",seq_len(n),"/tiny_r",seq_len(n),".2")
  paths <- function(x) file.path("tiny.snmf",as.vector(outer(x,c(".Q",".G",".snmfClass"),paste0)))
  keep <- c("tiny.geno","tiny.snmf/masked/tiny_I.geno",paths(stems[1]))
  stopifnot(all(file.exists(c(keep,paths(stems)))),identical(result@snmfClass.files,paste0(stems,".snmfClass")),
            identical(LEA::load.snmfProject("tiny.snmfProject"),result))
  if(n==1L){
   previous <- inventory()
   stopifnot(!anyNA(previous$hash[!file.info(previous$path)$isdir]))
   write.csv(previous,paste0(args[8],".baseline.csv"))
   hashes <- tools::md5sum(keep)
   dates <- file.info(keep)$mtime
  } else stopifnot(identical(hashes,tools::md5sum(keep)),identical(dates,file.info(keep)$mtime))
  record(paste(step,"OK"))
  if(mode=="new") break
 }
 if(mode!="S"){
  stopifnot(step==mode)
  tmp <- paste0(args[9],".pending")
  writeLines(sprintf('{"pid":%d,"nonce":"%s","state":"QUIESCENT"}',Sys.getpid(),args[10]),tmp)
  stopifnot(file.rename(tmp,args[9]))
  deadline <- min(limit,tick()+30)
  while(!file.exists(args[11]) && tick()<deadline) Sys.sleep(.2)
  stopifnot(file.exists(args[11]))
 }
}
