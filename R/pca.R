pca <- function(input.file, 
    K, 
    center = TRUE, 
    scale  = FALSE) 
{
    # test arguments and init
    base = getwd()
    input = analysisInput(input.file, base, "lfmm")
    input.file = input$target
    #K
    K = test_integer("K", K, 0);
    if (K < 0)
        stop("'K positive.")
    # center
    center = test_logical("center", center, 1);
    # scaled
    scale = test_logical("scale", scale, 0);
    if (length(center) != 1L || anyNA(center) || length(scale) != 1L || anyNA(scale))
        stop("center and scale must each be one logical value.")
    root = dirname(input.file)
    stem = basename(setExtension(input.file, ""))
    dir = file.path(root, paste0(stem, ".pca"))
    project.file = file.path(root, paste0(stem, ".pcaProject"))
    checkProjectPending(root, c(project.file, dir, input$outputs))
    checkPathDirectory(dir, root)
    checkNewPaths(c(dir, project.file))
    files = file.path(dir, paste0(stem, c(".eigenvalues", ".eigenvectors",
                                        ".sdev", ".projections")))
    checkNewPaths(files)
    native = nativePath(c(input.file, files))
    validatePlannedPaths(c(unique(c(input$source, if (!length(input$outputs)) input.file)),
                          project.file, input$outputs, files))
    stage <- NULL
    on.exit(if (!is.null(stage)) closeProjectStage(stage), add = TRUE)
    suspendInterrupts(stage <- newProjectStage(root))
    work.dir = file.path(stage$path, basename(dir))
    createProjectDirectory(work.dir)
    preflightProjectPublication(stage, c(project.file, dir, files, input$outputs),
        c(file.path(stage$path, basename(project.file)), work.dir,
          file.path(work.dir, basename(files)),
          if (length(input$outputs)) file.path(stage$path, "converted", basename(input$outputs))), dir)
    validatePlannedPaths(file.path(work.dir, basename(files)))
    native = nativePath(c(convertAnalysisInput(input, stage), file.path(work.dir, basename(files))))
    dims = projectShape(native[1L])

    print("******************************");
    print(" Principal Component Analysis ");
    print("******************************");

    # run
    L = 0; n = 0;
        resC = .C("R_pca", 
        native[1L], native[2L], native[3L], native[4L], native[5L],
        n = as.integer(n),
        L = as.integer(L),
        K = as.integer(K),
        as.integer(center),
        as.integer(scale)
    );

    # save res 
    res = new("pcaProject");
    res@projDir = paste0(root, if (endsWith(root, "/")) "" else "/")
    res@pcaDir = paste0(basename(dir), "/")
    res@n = as.integer(resC$n);
    res@L = as.integer(resC$L);
    res@K = as.integer(resC$K);
    res@center = center;
    res@scale = scale;
    res@input.file = basename(input.file);
    res@eigenvalue.file = basename(files[1L]);
    res@eigenvector.file = basename(files[2L]);
    res@sdev.file = basename(files[3L]);
    res@projection.file = basename(files[4L]);

    res@pcaProject.file = basename(project.file)
    if (!identical(as.double(c(res@n, res@L)), as.double(dims)))
        stop("Invalid PCA returned dimensions.")
    for (i in seq_along(files))
        checkProjectShape(file.path(work.dir, basename(files)[i]),
                          res@n, c(1L, res@K, 1L, res@K)[i])
    header = stageProjectHeader(stage, res, "pca")
    conversions = stageConversions(stage, input)
    publishProject(stage, c(conversions, work.dir, header),
                   c(if (length(conversions)) input$outputs, dir, project.file),
                   verify = function() readProjectState(project.file, "pca", dimensions = FALSE))

    res
}
