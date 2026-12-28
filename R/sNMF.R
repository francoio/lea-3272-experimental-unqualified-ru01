snmf <- function(input.file, 
    K, 
    project = "continue",
    repetitions = 1,
    CPU = 1, 
    alpha = 10, 
    tolerance = 0.00001, 
    entropy = FALSE,
    percentage = 0.05,
    I, 
    iterations = 200, 
    ploidy = 2, 
    seed = -1, 
    Q.input.file)
{

    ###########################
    # test arguments and init #
    ###########################

    base = getwd()
    input = analysisInput(input.file, base, "geno")
    input.file = input$target
    # K
    if (!length(K))
        stop("Specify at least one K.")
    for (k in seq_along(K)) {
        K[k] = test_integer("K", K[k], NULL)
        if (K[k] <= 0)
            stop("'K' argument has to be positive.")
    }
    # alpha
    alpha = test_double("alpha", alpha, 10)
    if (alpha < 0)
        alpha = 0
    # tolerance
    tolerance = test_double("tolerance", tolerance, 0.0001)
    if (tolerance <= 0)
        tolerance = 0.0001
    # entropy
    entropy = test_logical("entropy", entropy, FALSE)
    # percentage
    percentage = test_double("percentage", percentage, 0)
    if (entropy && (percentage < 0 || percentage >= 1))
        percentage = 0.05
    else if (!entropy)
        percentage = 0
    # iterations
    iterations = test_integer("iterations", iterations, 200)
    if (iterations <= 0)
        iterations = 200;
    # ploidy
    ploidy = test_integer("ploidy", ploidy, 0)
    if (ploidy <= 0)
        ploidy = 0;
    # CPU    
    CPU = test_integer("CPU", CPU, 1)
    if (length(CPU) != 1L || is.na(CPU))
        stop("CPU must be one finite integer.")
    if (CPU <= 0)
        CPU = 1;
    if(Sys.info()['sysname'] == "Windows")
        CPU = 1;
    # An empty string is the native sentinel for no initial Q matrix.
    if (missing(Q.input.file))
        Q.input.file = ""
    native.Q = if (identical(Q.input.file, "")) "" else
        nativePath(inputPath(Q.input.file, "Q.input.file", base, "Q"))
    # I    
    I = test_integer("I", I, 0)
    if (I < 0)
        stop("'I' argument has to be of type positive.")
    # repetitions
    repetitions = test_integer("repetitions", repetitions, 1)
    if (!is.finite(alpha) || !is.finite(tolerance) || !is.finite(percentage) ||
        (entropy && percentage <= 0) ||
        ploidy >= .Machine$integer.max ||
        length(repetitions) != 1L || is.na(repetitions) || repetitions <= 0L)
        stop("Invalid sNMF fit or repetition arguments.")
    # project
    if (missing(project))
    project = "continue"
    else if (!(project %in% c("continue", "new", "force")))
        stop("A project argument can be 'continue', 'new' or 'force'.");
    
    ####################
    # call the project #
    ####################

    paths = projectPaths(input.file, "snmf", project)
    proj = paths$project
    runs = analysisRuns(paths, K, repetitions)
    masked.dir = file.path(paths$directory, "masked")
    checkPathDirectory(masked.dir, paths$root)
    mask.leaf = paste0(paths$stem, "_I.geno")
    masked.file = file.path(masked.dir, mask.leaf)
    if (entropy && projectOccupied(masked.file))
        checkProjectReplacement(masked.file)
    planned = c(paths$metadata, input$outputs, if (entropy) masked.file,
                unlist(lapply(runs, `[[`, "files"), use.names = FALSE))
    validatePlannedPaths(c(unique(c(input$source, if (!length(input$outputs)) input.file)), planned))
    if (nzchar(native.Q)) {
        validatePlannedPaths(c(native.Q, unique(c(input$source, if (!length(input$outputs)) input.file)), planned))
        if (paths$replace && startsWith(normalizePath(native.Q, winslash = "/", mustWork = TRUE),
                                        paste0(paths$directory, "/")))
            stop("Replacement would remove the initial Q input.")
    }
    stage <- NULL
    on.exit(if (!is.null(stage)) closeProjectStage(stage), add = TRUE)
    suspendInterrupts(stage <- newProjectStage(paths$root))
    runs = stageAnalysisRuns(runs, paths, stage)
    preflightAnalysisPublication(stage, paths, input, runs, if (entropy) masked.file)
    native.input = nativePath(convertAnalysisInput(input, stage))
    dims = projectShape(native.input, TRUE)
    if (entropy)
        validatePlannedPaths(file.path(stage$path, paste0("mask-", seq_len(repetitions)), mask.leaf))
    native.masked = native.input
    if (nzchar(native.Q) && (length(unique(K)) != 1L ||
                           !identical(as.double(projectShape(native.Q)),
                                      as.double(c(dims[1L], K[1L])))))
        stop("Incompatible initial Q matrix dimensions.")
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

        if (entropy) {
            private.mask.dir = file.path(stage$path, paste0("mask-", r))
            createProjectDirectory(private.mask.dir)
            native.masked = nativePath(file.path(private.mask.dir, mask.leaf))
            create.dataset(native.input, native.masked, s, percentage)
            if (!identical(as.double(projectShape(native.masked, TRUE)), as.double(dims)))
                stop("Invalid prepared mask dimensions.")
        }
        publish.mask = entropy
        for (k in K) {
            print("*************************************");
            p = paste("* sNMF K =",k," repetition",r,"     *");
            print(p);
            print("*************************************");

            run.index = run.index + 1L
            run = runs[[run.index]]
            re = run$number
            createProjectDirectory(run$directory)
            Q.output.file = run$files[1L]
            G.output.file = run$files[2L]
            snmfClass.file = run$files[3L]

            all.ce = 0;
            masked.ce = 0;
            n = 0;
            L = 0;
            resC = .C("R_sNMF", 
                native.masked,
                as.integer(k),
                as.double(alpha),
                as.double(tolerance),
                as.double(0.0),
                as.integer(iterations),
                s = as.integer(s),
                as.integer(ploidy),
                as.integer(CPU),
                native.Q,
                run$native[1L],
                run$native[2L],
                as.integer(I),
                all.ce = as.double(all.ce),
                masked.ce = as.double(masked.ce),
                n = as.integer(n),
                L = as.integer(L)
            );
    
            # calculate crossEntropy
            if (entropy) {
                ce = cross.entropy.estimation(native.input, k, native.masked,
                    run$native[1L], run$native[2L], ploidy)
                all.ce = ce$all.ce
                masked.ce = ce$masked.ce
            }
        
            # creation of the res file
            res = new("snmfClass")
            res@directory = paste("K", k, "/run", re, "/", sep="")

            # file snmfClass
            res@snmfClass.file  = basename(snmfClass.file);
            res@K = as.integer(k);
            res@run = as.integer(re);
            res@CPU = as.integer(CPU);
            res@seed = resC$s;
            res@alpha = alpha;
            res@percentage = percentage;
            res@I = as.integer(I);
            res@iterations = as.integer(iterations);
            res@entropy = entropy;
            res@tolerance = tolerance;
            res@crossEntropy = masked.ce;
            res@ploidy = as.integer(ploidy);
            res@Q.input.file = Q.input.file;
            res@Q.output.file = basename(Q.output.file);
            res@G.output.file = basename(G.output.file);
            save.snmfClass(res, file.path(run$directory, res@snmfClass.file))

            proj@n = resC$n;
            proj@L = resC$L;
            proj = addRun.snmfProject(proj, res);
            if (!identical(as.double(c(proj@n, proj@L)), as.double(dims)))
                stop("Invalid sNMF returned dimensions.")
            checkProjectShape(Q.output.file, proj@n, k)
            checkProjectShape(G.output.file, (as.double(if (ploidy == 0L) 2L else ploidy) + 1) * proj@L, k)
            mask = NULL
            if (publish.mask) {
                mask.dir = if (paths$replace) file.path(stage$path, basename(paths$directory), "masked") else
                    file.path(stage$path, "publish-mask")
                createProjectDirectory(mask.dir)
                mask = file.path(mask.dir, mask.leaf)
                if (!file.copy(native.masked, mask, overwrite = paths$replace))
                    stop("Cannot prepare the published sNMF mask.")
                publish.mask = FALSE
            }
            publishAnalysis(stage, paths, proj, "snmf", input, run,
                            if (!paths$replace) mask)
        }
        if (entropy) {
            tryCatch({
                removeProjectMember(native.masked, projectIdentity(native.masked))
                removeProjectMember(private.mask.dir, projectIdentity(private.mask.dir))
            }, error = function(e) {
                stage$keep <- TRUE
                message("Private mask residue retained at ", stage$path, ": ",
                        conditionMessage(e))
            })
        }
    }

    if (paths$replace)
        publishAnalysis(stage, paths, proj, "snmf", input)
    return(proj);
}
