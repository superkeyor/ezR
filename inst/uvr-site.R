# >>> ezR >>>
# written by ez.setup(): the packages of the project of `uvrr run`, else of the current folder, else of an activated project,
# else of ~/uvr/rho (RStudio opened from the Dock or the Start menu knows no project)
local({
    lib = Sys.getenv("UVR_LIBRARY")
    if (lib=="" && dir.exists(".uvr/library")) lib = normalizePath(".uvr/library")
    if (lib=="") lib = Sys.getenv("R_LIBS_USER")
    if (!grepl("[/\\\\]\\.uvr[/\\\\]library", lib)) lib = file.path(Sys.getenv(if (.Platform$OS.type=="windows") "USERPROFILE" else "HOME"), "uvr/rho/.uvr/library")
    .libPaths(c(strsplit(Sys.getenv("R_LIBS"), .Platform$path.sep)[[1]], lib))   # R_LIBS: set by tools for the R they start
})
# <<< ezR <<<
