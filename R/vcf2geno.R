
vcf2geno <- function(    input.file,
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

    N = 0; M = 0;

    # run method
    .C("R_vcf2geno", 
    nativePath(input.file),
    nativePath(output.file),
    as.integer(N),
    as.integer(M)
    );

    # create output 
    output.file;
}
