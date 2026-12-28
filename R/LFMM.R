lfmm <- function(input.file, 
    environment.file, 
    K,
    project = "continue", 
    d = 0,
    all = FALSE,
    missing.data = FALSE,
    CPU = 1,
    iterations = 10000,
    burnin = 5000,
    seed = -1, 
    repetitions = 1,
    epsilon.noise = 1e-3,
    epsilon.b = 1000,
    random.init = TRUE)
{

    ###########################
    # test arguments and init #
    ###########################

    base = getwd()
    input = analysisInput(input.file, base, "lfmm")
    input.file = input$target
    environment.file = inputPath(environment.file, "environment.file", base, "env")
    native.input = nativePath(input.file)
    native.environment = nativePath(environment.file)
    # K
    if (!length(K))
        stop("Specify at least one K.")
    for (k in seq_along(K)) {
        K[k] = test_integer("K", K[k], NULL)
        if (K[k] < 0)
            stop("'K' must be positive.")
    }
    all = test_logical("all", all, FALSE)
    if (all && !missing(d) && !is.null(d))
        stop("'d' must be omitted or NULL when 'all' is TRUE.")
    if (all || missing(d)) {
        nD = ncol(read.env(environment.file))
        d = seq_len(nD)
    } else {
        if (!length(d))
            stop("'d' must specify at least one covariate when 'all' is FALSE.")
        for (ndd in seq_along(d)) {
            d[ndd] = test_integer("nd", d[ndd], 1)
            if (d[ndd] <= 0)
                d[ndd] = 1
        }
    }
    # missing.data  
    missing.data = test_logical("missing.data", missing.data, FALSE)
    # CPU    
    CPU = test_integer("CPU", CPU, 1)
    if (length(CPU) != 1L || is.na(CPU))
        stop("CPU must be one finite integer.")
    if (CPU <= 0)
                CPU = 1;
    if(Sys.info()['sysname'] == "Windows")
        CPU = 1;
    if (CPU > 1L && any(K > 0L))
        stop("Parallel LFMM is unavailable in LEA 3.27.2 for K > 0. Use CPU = 1.")
        # iterations
    iterations = test_integer("iterations", iterations, 10000)
    if (iterations <= 0)
                stop("'iterations' must be positive.")
        # burnin
    burnin = test_integer("burnin", burnin, 5000)
    if (burnin <= 0)
        stop("'burnin' must be positive.")
    if (burnin >= iterations) {
        stop("the number of iterations for burnin (burnin) is greater",
            "than the  total number of iterations (iterations)")
    }
    # repetitions
    repetitions = test_integer("repetitions", repetitions, 1)
    # epsilon.noise
    epsilon.noise = test_double("epsilon.noise", epsilon.noise, 1e-3)
    if (epsilon.noise < 0)
        epsilon.noise = 1e-3;
    # b.epsilon
    epsilon.b = test_double("epsilon.b", epsilon.b, 1000)
    if (epsilon.b < 0)
        epsilon.b = 1000;
    # random.init 
    random.init = test_logical("random.init", random.init, TRUE)
    if (length(missing.data) != 1L || is.na(missing.data) ||
        length(random.init) != 1L || is.na(random.init) ||
        length(repetitions) != 1L || is.na(repetitions) || repetitions <= 0L ||
        !is.finite(epsilon.noise) || !is.finite(epsilon.b) ||
        trunc(epsilon.b) > .Machine$integer.max)
        stop("Invalid LFMM initialization or repetition arguments.")
    if (any(K > 0L) && iterations - burnin < 2)
        stop("LFMM requires at least two iterations after burn-in for K > 0.")
    # project
    if (missing(project)) 
        project = "continue"
    else if (!(project %in% c("continue", "new", "force"))) 
        stop("Project arguments are: 'continue', 'new' or 'force'.");


    ####################
    # call the project #
    ####################

    paths = projectPaths(input.file, "lfmm", project, environment.file)
    proj = paths$project
    runs = analysisRuns(paths, K, repetitions, if (all) nD else 1L,
                        if (all) list(d) else as.list(d), all)
    validatePlannedPaths(c(unique(c(input$source, if (!length(input$outputs)) input.file, environment.file)),
                          paths$metadata, input$outputs,
                          unlist(lapply(runs, `[[`, "files"), use.names = FALSE)))
    stage <- NULL
    on.exit(if (!is.null(stage)) closeProjectStage(stage), add = TRUE)
    suspendInterrupts(stage <- newProjectStage(paths$root))
    runs = stageAnalysisRuns(runs, paths, stage)
    preflightAnalysisPublication(stage, paths, input, runs)
    native.input = nativePath(convertAnalysisInput(input, stage))
    dims = projectShape(native.input)
    env.dims = projectShape(environment.file)
    if (dims[1L] != env.dims[1L] || any(d < 1L | d > env.dims[2L]) ||
        (all && nD != env.dims[2L]))
        stop("Incompatible LFMM input dimensions.")
    run.index = 0L

    ################################
    # launch each run sequentially #
    ################################

    for (r in 1:repetitions) {
        # set the seed
        if (is.na(seed[r]))
            s = -1
        else 
            s = seed[r]
        s = test_integer("seed", s, as.integer(runif(1)*.Machine$integer.max))
        if (s == -1) 
            s = as.integer(runif(1)*.Machine$integer.max)
        set.seed(s) # init seed

        for (k in K) {

            if (all) {
                print("*************************************");
                p = paste("* lfmm K =",k," repetition",r," all     *");
                print(p);
                print("*************************************");

                run.index = run.index + 1L
                run = runs[[run.index]]
                re = run$number
                createProjectDirectory(run$directory)
                output.prefix = run$prefix

                dic = 0
                dev = 0
                L = 0
                n = 0
                D = 0
                resC = .C("R_LFMM", 
                    native.input,
                    run$native,
                    native.environment,
                    n = as.integer(n),
                    L = as.integer(L),
                    D = as.integer(D),
                    d[1L],
                    as.integer(k),
                    as.integer(iterations),
                    as.integer(burnin),
                    as.integer(CPU),
                    s = as.integer(s),
                    as.integer(missing.data),
                    as.integer(all),
                    dic = as.double(dic),
                    dev = as.double(dev),
                    epsilon.noise,
                    epsilon.b,
                    random.init
                );

                for (nd in 1:nD) { 
                    # creation of the res file
                    res = new("lfmmClass");
                    res@directory = paste("K", k, "/run", re, "/", sep="")
                    res@zscore.file = basename(normalizePath(paste(output.prefix,
                        "_a",nd, ".",k,".zscore",sep="")));
                    res@lfmmClass.file = basename(paste(output.prefix, 
                        "_a",nd,".",k,".lfmmClass",sep=""));
                    res@K = as.integer(k);
                    res@run = as.integer(re);
                    res@d = as.integer(nd);
                    res@Niter = as.integer(iterations);
                    res@burn = as.integer(burnin);
                    res@CPU = as.integer(CPU);
                    res@seed = as.integer(s);
                    res@missing.data = missing.data;
                    res@all = all;
                    res@epsilon.noise = epsilon.noise;
                    res@epsilon.b = epsilon.b;
                    res@random.init = random.init;
                    res@seed = resC$s
                    # res@inflationFactor = inflationFactorEstimation(res)
                    res@deviance = resC$dev;
                    res@DIC = resC$dic;
                    s = resC$s
                    save.lfmmClass(res, file.path(run$directory, res@lfmmClass.file));

                    proj@n = as.integer(resC$n);
                    proj@L = as.integer(resC$L);
                    proj@D = as.integer(resC$D);
                    proj = addRun.lfmmProject(proj, res);
                }
                checkPreparedLfmm(run, proj, d, k, TRUE, dims, env.dims)
                publishAnalysis(stage, paths, proj, "lfmm", input, run)
            } else {
                for (nd in d) {
                    print("********************************");
                    p = paste("* K =",k," repetition",r," d =",nd,"  *");
                    print(p);
                    print("********************************");
            
                    run.index = run.index + 1L
                    run = runs[[run.index]]
                    re = run$number
                    createProjectDirectory(run$directory)
                    output.prefix = run$prefix

                    dic = 0; dev = 0; L = 0;
                    n = 0; D = 0;
                    resC =  .C("R_LFMM", 
                        native.input,
                        run$native,
                        native.environment,
                        n = as.integer(n),
                        L = as.integer(L),
                        D = as.integer(D),
                        as.integer(nd),
                        as.integer(k),
                        as.integer(iterations),
                        as.integer(burnin),
                        as.integer(CPU),
                        s = as.integer(s),
                        as.integer(missing.data),
                        as.integer(all),
                        dic = as.double(dic),
                        dev = as.double(dev),
                        epsilon.noise,
                        epsilon.b,
                        random.init
                    );

                    # creation of the res file
                    res = new("lfmmClass");
                    res@zscore.file = basename(normalizePath(paste(output.prefix,
                        "_s",nd,".",k,".zscore",sep="")));
                    res@lfmmClass.file = basename(paste(output.prefix, 
                        "_s",nd,".",k,".lfmmClass",sep=""));
                    res@directory = paste("K", k, "/run", re, "/", sep="")
                    res@K = as.integer(k);
                    res@run = as.integer(re);
                    res@d = as.integer(nd);
                    res@Niter = as.integer(iterations);
                    res@burn = as.integer(burnin);
                    res@CPU = as.integer(CPU);
                    res@seed = as.integer(s);
                    res@missing.data = missing.data;
                    res@all = all;
                    res@epsilon.noise = epsilon.noise;
                    res@epsilon.b = epsilon.b;
                    res@random.init = random.init;
                    res@seed = resC$s
                    # res@inflationFactor = inflationFactorEstimation(res)
                    res@deviance = resC$dev;
                    res@DIC = resC$dic;
                    s = resC$s
                    save.lfmmClass(res, file.path(run$directory, res@lfmmClass.file));

                    proj@n = as.integer(resC$n);
                    proj@L = as.integer(resC$L);
                    proj@D = as.integer(resC$D);
                    proj = addRun.lfmmProject(proj, res);
                    checkPreparedLfmm(run, proj, nd, k, FALSE, dims, env.dims)
                    publishAnalysis(stage, paths, proj, "lfmm", input, run)
                } 
            }
        }    
    }
    if (paths$replace)
        publishAnalysis(stage, paths, proj, "lfmm", input)
    message("lfmm uses a very naive imputation method which has low power when genotypes are missing: See impute() for a better imputation method.")
    message("Note that lfmm has an improved estimation algorithm implemented in lfmm2, which should be the prefered option.")
    return(proj)
} 
