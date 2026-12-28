create.dataset <- function(input.file, output.file, seed = -1, 
    percentage = 0.05) 
{
    # test arguments and init
    # input file
    input.file = test_character("input.file", input.file, NULL)
    # percentage
    percentage = test_double("percentage", percentage, 0.05)
    if (length(percentage) != 1L || !is.finite(percentage) ||
        percentage <= 0 || percentage >= 1)
        stop(paste("'percentage' argument has to be of type double and ",
            "between 0 and 1.", sep=""))

    conversion <- legacyConversionPlan(input.file)
    # output file    
    tmp = sub("([^.]+)\\.[[:alnum:]]+$", "\\1_I.geno", conversion$target)
    output.file = test_character("output.file", output.file, tmp)
    preflightExternalPaths(c(conversion$outputs, output.file),
                           unique(c(input.file, if (!length(conversion$outputs)) conversion$target)))
    native.input = nativePath(test_input_file(path.expand(input.file), "geno"))
    native.output = nativePath(path.expand(output.file))
    # seed
    seed = test_integer("seed", seed, 
        as.integer(runif(1)*.Machine$integer.max))
    if (seed == -1) 
        seed = as.integer(runif(1)*.Machine$integer.max)
    set.seed(seed) # init seed
    print(seed)
    print("*************************************");
    print("*          create.dataset            *");
    print("*************************************");

    # run method
    .C("R_createDataSet", 
    native.input,
    as.integer(seed),
    as.double(percentage),
    native.output
    );

    # create output 
    return(output.file);
}
