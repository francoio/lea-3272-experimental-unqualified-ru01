source("guard.R")
root <- tempfile("LEA-G-")
stopifnot(dir.create(root))
observe <- function(d) {
    print(LEA:::projectIdentity(d))
    Sys.setenv(MP4_DIR=normalizePath(d,winslash="\\",mustWork=TRUE))
    stopifnot(system2(file.path(Sys.getenv("SystemRoot"),"System32","WindowsPowerShell","v1.0","powershell.exe"),
                     c("-NoProfile","-NonInteractive","-File","descriptor.ps1"))==0)
}
observe(root)
withCallingHandlers({
    stage <- LEA:::newProjectStage(root)
    observe(stage$path)
},error=function(err) {
    print(conditionMessage(err))
    for(frame in sys.frames()) {
        obj <- get0("stage",envir=frame,inherits=FALSE)
        if(is.environment(obj) && isTRUE(dir.exists(obj$path))) {
            try(observe(obj$path))
            try(print(LEA:::projectPath("check",obj$path)))
            try(print(identical(LEA:::projectIdentity(obj$path),obj$identity)))
            break
        }
    }
})
