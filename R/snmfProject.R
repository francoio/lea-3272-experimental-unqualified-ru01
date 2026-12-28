#create Class sNMF Project
setClass("snmfProject",
    slots = c(snmfProject.file = "character", projDir = "character", snmfDir = "character", 
        input.file = "character", runs = "list", K="integer",
        snmfClass.files = "vector", n="integer", L="integer",
        creationTime = "POSIXct")
)



# addRun

setGeneric("addRun.snmfProject", function(project="snmfProject", 
    run="snmfClass") attributes("snmfProject"));
setMethod("addRun.snmfProject", signature(project="snmfProject", 
    run="snmfClass"),
    function(project, run) {
        project@runs[[length(project@runs) + 1]] = run
        project@K = c(project@K, run@K)
        project@snmfClass.files = c(project@snmfClass.files, paste(run@directory, run@snmfClass.file, sep=""))

        return(project)
    }
)

# getRuns

setGeneric("getRuns.snmfProject", function(object, ...) 
    standardGeneric("getRuns.snmfProject"));
setMethod("getRuns.snmfProject", "snmfProject",
    function(object, K) {
        #check of K
        if (missing(K)) {
            K = object@K;
        } else if (!(all(K %in% object@K))) {
            stop("Unknown K!")
        } 
        K = unique(K)
        res = list()
        # check of the run number
        for (ku in K) {
            for (rep in which(object@K == ku))
                res[[length(res) + 1]] = object@runs[[rep]]
        }
        res
    }
)

# plot

# display lambda for a value of d, and a Manhattan plot for a value of K. 
setMethod("plot", "snmfProject",
    function(x, ...){
        s = summary(x);
        axe = NULL
        K = sort(unique(x@K))
        
        for (k in 1:length(K)) {
            tK = FALSE
            for (w in which(x@K == K[k])) {
                if (x@runs[[w]]@entropy)
                    tK = TRUE;
            }
            if (tK)
                axe = c(axe, K[k])        
        }

        plot(axe, s$crossEntropy[1,], ylab="Cross-entropy", 
                xlab="Number of ancestral populations",     ...)
    }
)

# G

setGeneric("G",  function(object, K, run) matrix)
setMethod("G", "snmfProject",
    function(object, K, run) {
        
        #check K
        if (missing(K)) {
            # if only one, that is the one
            if (length(unique(object@K)) == 1) {
                K = unique(object@K)
            } else {
                stop("Please choose a value of K among: ", 
                    paste(unique(object@K), collapse=" "))
            }
        } else {
            if (length(K) > 1) {
                stop("K is")  ## TODO 
            }
            K = test_integer("K", K, NULL)
            if (!(K %in% unique(object@K))) {
                stop(paste("No run exists for K = ", K,
                    ". Please, choose a value of K among: ", 
                    paste(unique(object@K), collapse=" "),sep=""))
            }
        }

        # check of run
        r = which(object@K == K)
        if (missing(run)) {
            if (length(r) > 1) {
                stop(paste(length(r)," runs have been performed for K =", K,
                    ".\n", "Please choose one with the paramater 'run'"))
            } else {
                run = 1;
            }
        } else { 
            run = test_integer('run', run, NULL)
            if (run > length(r)) {
                stop(paste("You chose run number ", run,". But only ", 
                length(r)," run(s) have been performed.", sep=""))
            }
        } 
            
        R = Gvalues(object@runs[[r[run]]], paste(object@projDir, object@snmfDir, sep = ""))

        return(R)
    }
)

# Q

setGeneric("Q",  function(object, K, run) matrix)
setMethod("Q", "snmfProject",
    function(object, K, run) {
        
        #check K
        if (missing(K)) {
            # if only one, that is the one
            if (length(unique(object@K)) == 1) {
                K = unique(object@K)
            } else {
                stop("Please, choose a value of K among: ", 
                    paste(unique(object@K), collapse=" "))
            }
        } else {
            K = test_integer('K', K, NULL)
            if (!(K %in% unique(object@K))) {
                stop(paste("No run exists for K = ", K,
                    ". Please, choose a value of K among: ", 
                    paste(unique(object@K), collapse=" "),sep=""))
            }
        }
        # check of run
        r = which(object@K == K)
        if (missing(run)) {
            if (length(r) > 1) {
                stop(paste(length(r)," runs have been performed for K =", K,
                    ".\n","Please choose one with the paramater 'run'", sep=""))
            } else {
                run = 1;
            }
        } else {
            run = test_integer('run', run, NULL)
            if (run > length(r)) {
                stop(paste("You chose run number ", run,". But only ", 
                length(r)," run(s) have been performed.", sep=""))
            }
        } 
            
        R = Qvalues(object@runs[[r[run]]], paste(object@projDir, object@snmfDir, sep = ""))

        return(R)
    }
)

# crossEntropy

setGeneric("cross.entropy", function(object, K, run) vector)
setMethod("cross.entropy", "snmfProject",
    function(object, K, run) {

        #check of K
        if (missing(K)) {
            # if only one, that is the one
            if (length(unique(object@K)) == 1) {
                K = unique(object@K)
            } else {
                stop(paste("Please, choose a value of K among: ", 
                    paste(unique(object@K), collapse=" "), sep=""))
            }
        } else if (!(K %in% unique(object@K))) {
            stop(paste("No run exists for K = ", K,
                ". Please, choose a value of K among: ", 
                paste(unique(object@K), collapse=" "),sep=""))
        }

        # check of run
        r = which(object@K == K)
        if (missing(run)) {
            run = 1:length(r);
        } 

        colnames = paste("K =", K)
        rownames = NULL
        res = NULL
        for (i in run) {
            if (i > length(r)) {
                stop(paste("You chose run number ", i,". But only ", 
                length(r)," run(s) have been performed.", sep=""))
            }
            if (object@runs[[r[i]]]@entropy) { 
                rownames = c(rownames, paste("run", i)) 
                res = c(res, object@runs[[r[i]]]@crossEntropy)
            }
        } 
            
        if (length(res) == 0) {
            cat(paste("The selected runs are without cross-entropy", 
                "criterion estimation!\n"))
            return(NULL);
        } else {
            return(matrix(res, dimnames = list(rownames, colnames)));
        }
    }
) 


# snmf-pvalues
setGeneric("snmf.pvalues", function(object, genomic.control, lambda, ploidy, entropy, fisher,  K, run) list)
setMethod("snmf.pvalues", "snmfProject",
          function(object, genomic.control, lambda, ploidy, entropy, fisher, K, run) {
           
             # check for fisher test
            if (missing(fisher)) {
              fisher <- TRUE
            }

           # check for genomic control
            if (missing(genomic.control)) {
              genomic.control <- TRUE
            }
            
            # check for lambda
            if (missing(lambda)) {
              lambda <-  1.0
            }
  

            # check for run
 
            if (missing(run)) {
              if (entropy) {
                ce <-  cross.entropy(object, K)
                run <-  which.min(ce) 
                } else {
                  stop("Run number is missing.") 
                }
            }
            
            if (length(run) > 1) {
              stop("Select a single run number.")
            }
            
            # check for ploidy
            if (missing(ploidy)) {
              stop("The ploidy parameter is missing without any default value.")
            }
            if (ploidy > 2) {
              stop("Choose option among ploidy = 1 or ploidy = 2.")
            }
            
            # estimate Fst            
            l <-  nrow(G(object, K, run))
            q <-  apply(Q(object, K, run), MARGIN = 2, mean)
            
            if (ploidy == 2) {
                G1.t <-  G(object, K, run)[seq(2,l,by = 3),]
                G2.t <-  G(object, K, run)[seq(3,l,by = 3),]
                freq <-  G1.t/2 + G2.t
              } else {
                freq <-  G(object, K, run)[seq(2,l,by = 2),]
              }
            
            H.s <-  apply(freq*(1-freq), MARGIN = 1, FUN = function(x) sum(q*x))
            P.t <-  apply(freq, MARGIN = 1, FUN = function(x) sum(q*x))
            H.t <-  P.t*(1-P.t)
            fst <-  1 - H.s/H.t
            
            
            # compute the z-scores
            
            n <-  nrow(Q(object, K, run))
            
            fst[fst<0] <-  0.000001
            
            zsq <- fst*(n-K)/(1-fst)
            
            if (genomic.control) {
              if (!fisher) {
              gif <- median(zsq)/qchisq(0.5, df = K-1) } else {
              gif <- median(zsq)/qf(0.5, df1 = K-1, df2 = n-K) }
              }
           else {
              gif <- lambda }
            
            if (!fisher) {
              snmf.pvalues <-  pchisq(zsq/gif, df = K-1, lower.tail = FALSE)}
            else {
              snmf.pvalues <-  pf(zsq/gif, df1 = K-1, df2 = n-K, lower.tail = FALSE)
            }
            
            return(list(pvalues = snmf.pvalues, GIF = gif))
          }
)

#impute

setGeneric("impute",  function(object, input.file, method, K, run) NULL)
setMethod("impute", "snmfProject",
          function(object, input.file, method, K, run) {
            
            
            # check input file
            
            
            if (missing(input.file))
                stop("Missing input file: geno or lfmm format")
            source <- test_character("input.file", input.file, NULL)
            conversion <- legacyConversionPlan(source, "lfmm")
            out.file <- paste0(conversion$target, "_imputed.lfmm")

            #check  K
            if (missing(K)) {
              # if only one, that is the one
              if (length(unique(object@K)) == 1) {
                K = unique(object@K)
              } else {
                stop("Please, choose a value of K among: ", 
                     paste(unique(object@K), collapse = " "))
              }
            } else {
              if (length(K) > 1) {
                stop("K is")  ## TODO 
              }
              K = test_integer("K", K, NULL)
              cat(paste("Missing genotype imputation for K =",K,"\n"))
              
              if (!(K %in% unique(object@K))) {
                stop(paste("No run exists for K = ", K,
                           ". Please, choose a value of K among: ", 
                           paste(unique(object@K), collapse=" "),sep=""))
              }
            }
            
            # check of run
            r = which(object@K == K)
            if (missing(run)) {
              if (length(r) > 1) {
                stop(paste(length(r)," runs have been performed for K =", K,
                           ".\n", "Please choose one run with the parameter 'run'"))
              } else {
                run = 1;
              }
            } else { 
              run = test_integer('run', run, NULL)
              cat(paste("Missing genotype imputation for run =",run,"\n"))
              
              
              if (run > length(r)) {
                stop(paste("You chose run number ", run,"but only ", 
                           length(r),"run(s) were performed.", sep=""))
              }
            } 
            
            
            # check of method
            if (missing(method)) {
              method = "mode" 
              } else { 
                method = test_character('method', method, NULL)
                if ( sum(method == c("random","mode")) < 1 ) 
                  {stop("method must be 'mode' or 'random'.")}
              } 
            
            
            fit <- object@runs[[r[run]]]
            prefix <- paste0(object@projDir, object@snmfDir, fit@directory)
            protected <- c(source, paste0(prefix, fit@Q.output.file),
                           paste0(prefix, fit@G.output.file),
                           if (!length(conversion$outputs)) conversion$target)
            checkProjectPending(object@projDir,
                                c(file.path(object@projDir, object@snmfProject.file),
                                  file.path(object@projDir, object@snmfDir)))
            destinations <- vapply(c(conversion$outputs, out.file), dispatchPath, character(1))
            for (parent in unique(dirname(destinations)))
                checkProjectPending(parent, destinations[dirname(destinations) == parent])
            preflightExternalPaths(c(conversion$outputs, out.file), unique(protected))
            input.file <- test_input_file(path.expand(source), "lfmm")

            dat <- read.lfmm(input.file)
            if (!(9 %in% dat)) {stop("Missing data must be encoded as 9.")} 
            QQ <- Q(object, K, run)
            GG <- t(G(object, K, run))
            nploidy <- ncol(GG)/object@L 
            
            X <-  QQ %*% GG
            
            for (i in 1:nrow(dat)){
              mat <- matrix(X[i,], nrow = nploidy, byrow = FALSE)
              
              if (method == 'mode') {
                wm <- apply(mat, 2, which.max) 
                } else { 
                  wm <- apply(mat, 2, FUN = function(x) sample(1:nploidy, 1, prob = x))
                }
              
              dat[i, dat[i,]==9] <- wm[dat[i,] == 9] - 1  
              
            }
            write.lfmm(R = dat, output.file = out.file )
            
            rm(X)
            rm(dat)
            cat("Results are written in the file: ",
                out.file,"\n" )
          }
)



#barchart
setGeneric("barchart",  function(object, K, run, sort.by.Q = TRUE, lab = FALSE,...) list)
setMethod("barchart", "snmfProject",
          function(object, K, run, sort.by.Q = TRUE, lab = FALSE,...){
            
            #check  K
            if (missing(K)) {
              # if only one, that is the one
              if (length(unique(object@K)) == 1) {
                K = unique(object@K)
              } else {
                stop("Please choose a value of K among: ", 
                     paste(unique(object@K), collapse=" "))
              }
            } else {
              if (length(K) > 1) {
                stop("K is")  ## TODO 
              }
              K = test_integer("K", K, NULL)
              
              if (!(K %in% unique(object@K))) {
                stop(paste("No run exists for K = ", K,
                           ". Please, choose a value of K among: ", 
                           paste(unique(object@K), collapse=" "),sep=""))
              }
            }
            
            # check of run
            r = which(object@K == K)
            if (missing(run)) {
              if (length(r) > 1) {
                stop(paste(length(r)," runs have been performed for K =", K,
                           ".\n", "Please choose one run with the parameter 'run'"))
              } else { run = 1 }
            } else { 
              run = test_integer('run', run, NULL)

              if (run > length(r)) {
                stop(paste("You chose run number ", run,". But only ", 
                           length(r)," run(s) have been performed.", sep=""))
              }
            } 
            
            QQ <- Q(object, K, run)
            
            if (sort.by.Q) {
              gr <- apply(QQ, MARGIN = 1, which.max)
              gm <-  max(gr)
              gr.o <-  order(sapply(1:gm, FUN = function(g) mean(QQ[,g])))
              gr <- sapply(gr, FUN = function(i) gr.o[i])
              or <-  order(gr)
              Qm <-  t(QQ[or,])
              class(Qm) <-  "matrix"
              graphics::barplot(height = Qm, ...)
              return(list(order = or))
            } else {
              Qm <-  t(QQ)
              class(Qm) <-  "matrix"
              graphics::barplot(height = Qm, ...)
              return(list(order = 1:nrow(QQ)))
            }
          }
)







# show

setMethod("show", "snmfProject",
    function(object) {
        cat("snmf Project\n\n")
        cat("snmfProject file:                ", object@snmfProject.file, "\n")
        cat("project directory:               ", object@projDir, "\n")
        cat("snmf results directory:          ", object@snmfDir, "\n")
        cat("date of creation:                ", object@creationTime, "\n")
        cat("input file:                      ", object@input.file, "\n")
        cat("number of individuals:           ", object@n, "\n")
        cat("number of loci:                  ", object@L, "\n")
        cat("number of ancestral populations: ", object@K, "\n")
        if (length(object@runs)) {
            for (i in 1:length(object@runs)) {
                cat("\n")
                cat("***** run *****\n");
                show(object@runs[[i]])
            }
        }
    }
)

# summary

setGeneric("summary", function(object) NULL)
setMethod("summary", "snmfProject",
    function(object) {
        K = sort(unique(object@K))
        rownames=c("with cross-entropy", "without cross-entropy", "total")
        colnames=paste("K =", K)
        rep = matrix(NA, ncol=length(K), nrow=3, 
            dimnames= list(rownames, colnames))
        for (k in 1:length(K)) {
            rep[3,k] = length(which(object@K == K[k]))
            rep[1,k] = 0;
            for (w in which(object@K == K[k])) {
                if (object@runs[[w]]@entropy)
                    rep[1,k] = rep[1,k] + 1
            }
            rep[2,k] = rep[3,k] - rep[1,k]
        }
        
        rownames = c("min", "mean", "max");
        ce = matrix(NA, ncol=length(K), nrow=3, 
            dimnames= list(rownames, colnames)); 
        for (k in 1:length(K)) {
            ceK = cross.entropy(object, K[k])
            if (!is.null(ceK)) { 
                ce[1,k] = min(ceK);
                ce[2,k] = mean(ceK);
                ce[3,k] = max(ceK);
            } else {
                ce[1,k] = NA
                ce[1,k] = NA
                ce[1,k] = NA
            }
        }
    list(repetitions=rep, crossEntropy=ce)
    }
)

# load

setGeneric("load.snmfProject", function(file="character") 
    attributes("snmfProject"))
setMethod("load.snmfProject", "character",
    function(file) readProjectState(file, "snmf")$project
)
# save

setGeneric("save.snmfProject", function(object) character)
setMethod("save.snmfProject", signature(object="snmfProject"),
    function(object) saveProjectRecord(object, file.path(object@projDir, object@snmfProject.file), "snmf")
)
# remove

setGeneric("remove.snmfProject", function(file="character") NULL)
setMethod("remove.snmfProject", "character",
    function(file) removeProjectState(file, "snmf")
)
# export

setGeneric("export.snmfProject", function(file, force) character)
setMethod("export.snmfProject", "character",
    function(file, force) exportProjectState(file, "snmf", test_logical("force", force, FALSE))
)
# import

setGeneric("import.snmfProject", function(zipFile, directory, force) attributes("snmfProject"))
setMethod("import.snmfProject", "character",
    function(zipFile, directory, force)
        importProjectState(zipFile, test_character("directory", directory, getwd()),
                           "snmf", test_logical("force", force, FALSE))
)
# combine

setGeneric("combine.snmfProject", function(combined.file, file.to.combine, force) attributes("snmfProject"))
setMethod("combine.snmfProject", signature(combined.file = "character", file.to.combine = "character"),
    function(combined.file, file.to.combine, force) {
        # file 
        test_character("combined.file", combined.file, NULL);
        # file 
        test_character("file.to.combine", file.to.combine, NULL);
        # force
        force = test_logical("force", force, FALSE)

        to.combine = load.snmfProject(file.to.combine)
        combined = load.snmfProject(combined.file)

        # check that the projects are compatible
        # check n
        if (to.combine@n != combined@n) {
            stop("The number of individuals (",combined@n," and ",to.combine@n,") are\n",
            "different in the two projects. The two following projects cannot be\n",
            "combined:", combined.file, "\n", file.to.combine, "\n\n")
        # check L    
        } else if (to.combine@L != combined@L) {
            stop("The number of loci (",combined@L," and ",to.combine@L,") are\n", 
            "different in the two projects. The two following projects cannot be\n",
            "combined:", combined.file, "\n", file.to.combine, "\n\n")
        } 
        # check input file name
        if (!force && basename(to.combine@input.file) != basename(combined@input.file)) { 
            stop("The names of the input file of the two projects are different \n",
                 ": ", basename(to.combine@input.file), ", ", basename(combined@input.file), "\n",
                 "Be cautious that only projects with the same input file can be\n",
                 "combined. If you still want to combine them, please use the ",
                 "option 'force == TRUE'\n\n") 
        }

        combineProjectRuns(combined.file, file.to.combine, combined, to.combine, "snmf")
    }
)
