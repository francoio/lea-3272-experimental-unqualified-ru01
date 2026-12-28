library(LEA)
args <- commandArgs(TRUE)
setwd(args[1])
print(sessionInfo())
print(file.info(".")[,c("mode","isdir")])
print(LEA:::projectPath("check",normalizePath(".")))
if(args[2]=="read") {
    if(args[3]=="pca") print(tracy.widom(load.pcaProject("genotypes.pcaProject")))
    else print(cross.entropy(load.snmfProject("genotypes.snmfProject"),K=4))
} else {
    data("tutorial")
    if(args[3]=="pca") {
        write.lfmm(tutorial.R,"genotypes.lfmm")
        pc <- pca("genotypes.lfmm",scale=TRUE)
        print(tracy.widom(pc))
    } else {
        write.geno(tutorial.R,"genotypes.geno")
        project <- snmf("genotypes.geno",K=1:10,entropy=TRUE,repetitions=10,
                        seed=101:110,project="new")
        print(cross.entropy(project,K=4))
    }
}
print(list.files(".",recursive=TRUE,all.files=TRUE))
