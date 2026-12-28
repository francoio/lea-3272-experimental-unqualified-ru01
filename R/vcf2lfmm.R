
vcf2lfmm <- function(    input.file,
            output.file = NULL,
            force = TRUE) 
{
    # test arguments and init
    # input file
        if(missing(input.file)) 
        stop("'input.file' argument is missing.")
    else if (!is.character(input.file))
        stop("'input.file' argument has to be of type character.")
    # check the extension
    test_extension(input.file, "vcf");
    # output file    
    if (!missing(output.file) && !is.character(output.file))
        stop("'output.file' argument has to be of type character.")
    else if (missing(output.file))
        output.file = setExtension(input.file, ".geno")
        # skip
    if (!force && skipExistingConversion(input.file, output.file))
        return(output.file)

    # The historical output.file argument controls reuse. Conversion itself
    # uses the source stem for both stages.
    geno <- setExtension(input.file, ".geno")
    lfmm <- setExtension(geno, ".lfmm")
    preflightExternalPaths(c(vcfOutputs(geno), lfmm), input.file)

    tmp.file <- vcf2geno(path.expand(input.file), path.expand(geno))
    if (file.info(tmp.file)$size == 0)
        stop("VCF conversion produced no retained loci; cannot create LFMM output.")
    geno2lfmm(tmp.file, path.expand(lfmm))
    lfmm
}
