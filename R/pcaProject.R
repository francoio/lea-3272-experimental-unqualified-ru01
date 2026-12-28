
# create cl PCA
setClass("pcaProject",
    slots = c(projDir="character",
        pcaDir = "character", 
        n="integer", L="integer", K="integer", 
        center="logical", scale="logical", 
        pcaProject.file ="character",
        input.file ="character",
        eigenvalue.file="character",
        eigenvector.file="character",
        sdev.file="character",
        projection.file="character")
)

# listMethods

listMethods_pcaProject <- function()
{
c(  "eigenvalues",
    "eigenvectors",
    "sdev",
    "projections"
);
}

# listSlots

#listSlots_pcaProject <- function()
#{
#c(    "directory", "n", "L", "K", "center",
#    "scale", "pcaProject_file", "input_file",
#    "eigenvalue_file", "eigenvector_file",
#    "sdev_file", "projection_file")
#}

.DollarNames.pcaProject <- function(x, pattern = "") {
    names <- listMethods_pcaProject()
    grep(pattern, names, value = TRUE )
}


#}listMethods_pcaProject() #c(listSlots_pcaProject(),listMethods_pcaProject())

# [
#setMethod("[", signature(x = "testClass", i = "ANY", j="ANY"),
#         function (x, i, j, ..., drop){
#             print("void function")
#         }
#)

# $

setMethod("$", "pcaProject",
    function(x, name) {

        nb = grep(paste("^",name,sep=""), listMethods_pcaProject(), 
            value = TRUE) 
        if (length(nb) == 0) {
            stop(paste("no $ attribute '", name, "' for the object of class ",
                class(x)[1] ,".",sep=""))
        } else if (length(nb) == 1) {
            do.call(nb, list(x));
        } else {
            stop(paste("Several $ attributes for object of class", class(x)[1],
                "start with", name, ":\n", paste(nb,collapse=" "), sep=""))
        }
    }
)

# eigenvalues

setGeneric("eigenvalues", function(object) matrix);
setMethod("eigenvalues", "pcaProject",
    function (object) {
        as.matrix(read.table(paste(object@projDir, object@pcaDir,
            object@eigenvalue.file, sep="")));
    }
)

# eigenvectors

setGeneric("eigenvectors", function(object) matrix);
setMethod("eigenvectors", "pcaProject",
    function (object) {
        as.matrix(read.table(paste(object@projDir, object@pcaDir, 
            object@eigenvector.file, sep = "")));
    }
)

# sdev

setGeneric("sdev", function(object) matrix);
setMethod("sdev", "pcaProject",
    function (object) {
        as.matrix(read.table(paste(object@projDir, object@pcaDir, 
            object@sdev.file, sep = "")));
    }
)

# projections

setGeneric("projections", function(object) matrix);
setMethod("projections", "pcaProject",
    function (object) {
        as.matrix(read.table(paste(object@projDir, object@pcaDir, 
            object@projection.file, sep = "")));
    }
)

# plot

setMethod("plot", "pcaProject",
    function(x, y, ...){
        plot(eigenvalues(x), ...)
    }
)

# show

setMethod("show", "pcaProject",
    function(object) {
        cat("* pca class *\n\n")
        cat("project directory:              ", object@projDir, "\n")
        cat("pca result directory:           ", object@pcaDir, "\n")
        cat("input file:                     ", object@input.file, "\n")
        cat("eigenvalue file:                ", object@eigenvalue.file, "\n")
        cat("eigenvector file:               ", object@eigenvector.file, "\n")
        cat("standard deviation file:        ", object@sdev.file, "\n")
        cat("projection file:                ", object@projection.file, "\n")
        cat("pcaProject file:                  ", object@pcaProject.file, "\n")
        cat("number of individuals:          ", object@n, "\n")
        cat("number of loci:                 ", object@L, "\n")
        cat("number of principal components: ", object@K, "\n")
        cat("centered:                       ", object@center, "\n")
        cat("scaled:                         ", object@scale, "\n")
    }
)

# summary

setGeneric("summary", function(object) NULL)
setMethod("summary", "pcaProject",
    function(object) {
        cat("Importance of components:\n");
        rownames = c("Standard deviation", "Proportion of Variance", 
            "Cumulative Proportion");
        colnames = paste("PC", 1:object@n, sep="");
        R = matrix(NA, ncol=object@K, nrow=3, 
            dimnames= list(rownames, colnames));
        R[1,] = sdev(object);
        e = eigenvalues(object);
        R[2,] = e/sum(e);
        R[3,] = cumsum(R[2,]);

        R
    }
)

# load

setGeneric("load.pcaProject", function(file="character") 
    attributes("pcaProject"))
setMethod("load.pcaProject", "character",
    function(file) readProjectState(file, "pca")$project
)
# save

setGeneric("save.pcaProject", function(x="pcaProject", file="character") NULL)
setMethod("save.pcaProject", signature(x="pcaProject", file="character"),
    function(x, file) saveProjectRecord(x, file, "pca")
)
# remove

setGeneric("remove.pcaProject", function(file="character")NULL)
setMethod("remove.pcaProject", "character",
    function(file) removeProjectState(file, "pca")
)
# tracyWidom

setGeneric("tracy.widom", function(object) matrix)
setMethod("tracy.widom", "pcaProject",
    function(object) {

    state = readProjectState(file.path(object@projDir, object@pcaProject.file),
                             "pca", dimensions = FALSE)
    if (!identical(object, state$project))
        stop("PCA object does not identify the selected project.")
    eigenvalue.input.file = projectMember(state$directory, object@eigenvalue.file)
    legacy.cache = setExtension(eigenvalue.input.file, "tracywidom")
    tracywidom.output.file = if (projectOccupied(legacy.cache)) legacy.cache else
        setExtension(eigenvalue.input.file, ".tracywidom")
    if (projectOccupied(tracywidom.output.file))
        projectMember(state$directory, basename(tracywidom.output.file))
    else
        validatePlannedPaths(c(eigenvalue.input.file, tracywidom.output.file))

    if (!file.exists(tracywidom.output.file)) {
        checkProjectPending(state$root, c(state$metadata, state$directory, tracywidom.output.file))
        projectPath("check", state$directory)

        print("*******************");
        print(" Tracy-Widom tests ");
        print("*******************");

        # test arguments and init
        # input file
        eigenvalue.input.file = test_character("input.file", 
            eigenvalue.input.file, NULL)
        # check extension 
        test_extension(eigenvalue.input.file, "eigenvalues")
        # output file 
        tracywidom.output.file = setExtension(eigenvalue.input.file,
            ".tracywidom")

        .C("R_tracyWidom",
            nativePath(eigenvalue.input.file),
            nativePath(tracywidom.output.file)
        );
    }
    read.table(tracywidom.output.file, header = TRUE)
        
    }
)

# export

setGeneric("export.pcaProject", function(file, force) character)
setMethod("export.pcaProject", "character",
    function(file, force) exportProjectState(file, "pca", test_logical("force", force, FALSE))
)
# import

setGeneric("import.pcaProject", function(zipFile, directory, force) attributes("pcaProject"))
setMethod("import.pcaProject", "character",
    function(zipFile, directory, force)
        importProjectState(zipFile, test_character("directory", directory, getwd()),
                           "pca", test_logical("force", force, FALSE))
)
