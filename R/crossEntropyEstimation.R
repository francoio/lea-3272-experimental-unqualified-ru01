cross.entropy.estimation <- function(input.file, K, masked.file, Q.file, 
    G.file, ploidy = 2) {

    # test arguments and init
    # input file
    input.file = test_character("input.file", input.file, NULL)
    conversion <- legacyConversionPlan(input.file)
    # K
    K = test_integer("K", K, NULL)
    if (K <= 0)
        stop("'K' argument has to be positive.")
    # masked data file
    tmp = setExtension(conversion$target, "_I.geno");
    masked.file = test_character("masked.file", masked.file, tmp)
    # check extension
    test_extension(masked.file, "geno")
    # Q file    
    tmp = paste(setExtension(conversion$target, ""), "_I.", K, ".Q", sep="")
    Q.file = test_character("Q.file", Q.file, tmp) 
    # check extension
    test_extension(Q.file, "Q")
    # G file
    tmp = paste(setExtension(conversion$target, ""), "_I.", K, ".G", sep="")
    G.file = test_character("G.file", G.file, tmp) 
    # check extension
    test_extension(G.file, "G")
    # ploidy
    ploidy = test_integer("ploidy", ploidy, 2)
    if (ploidy <= 0 || ploidy >= .Machine$integer.max)
        stop("'ploidy' argument has to be positive.")

    masked.file <- dispatchPath(masked.file)
    Q.file <- dispatchPath(Q.file)
    G.file <- dispatchPath(G.file)
    native.masked <- nativePath(masked.file)
    native.Q <- nativePath(Q.file)
    native.G <- nativePath(G.file)
    if (length(conversion$outputs)) {
        protected <- c(masked.file, Q.file, G.file)
        protected <- protected[file.exists(protected) | pathLink(protected)]
        preflightExternalPaths(conversion$outputs, c(input.file, protected))
    }
    input.file = test_input_file(path.expand(input.file), "geno")

    print("*************************************");
    print("*    cross-entropy estimation       *");
    print("*************************************");

    # run method
    all.ce = 0;
    masked.ce = 0;
        res = .C("R_crossEntropy", 
        nativePath(input.file),
        native.masked,
        native.Q,
        native.G,
        as.integer(K),
        as.integer(ploidy),
        all.ce = as.double(all.ce),
        masked.ce = as.double(masked.ce)
    )

    return(list(masked.ce=res$masked.ce, all.ce=res$all.ce))
}
