# paths, files and folders

# +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# environment, file, folder, os
# +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# options(warn=-1)  # turn off warning
# options(warn=0)  # turn back on warning

# shell.exec only exists on Windows
.shell.exec = function(f) shell.exec(f)

#' open a local file with default program (xlsx etc)
#' @param file path of the file
#' @note \code{\link{browseURL}} does the same
#' @export
ez.open = function(file) {
    # https://stackoverflow.com/a/10969105/2292993
    f=ez.fullpath(file)
    if (missing(f)) {
        stop('No file to open!')
    }
    f = path.expand(f)
    if (!file.exists(f)) {
        stop('File not found!')
    }
    if (grepl('w|W', .Platform$OS.type)) {
        ## we are on Windows
        .shell.exec(f)
    } else {
        if (grepl('darwin', version$os)) {
            ## Mac
            ez.execute(paste(shQuote('open'), shQuote(f)), wait = FALSE, ignore.stderr = TRUE)
        } else {
            ## Linux
            ez.execute(paste(shQuote('/usr/bin/xdg-open'), shQuote(f)), #nolint
                   wait = FALSE,
                   ignore.stdout = TRUE)
        }
    }
}

#' abspath, alias of \code{\link{normalizePath}}
#' @param ... passed to \code{\link{normalizePath}}
#' @export
ez.abspath = function(...) normalizePath(...)

#' returns the full path with resolving
#' @param path a path
#' @note Resolve ~, $HOME, %WinEnvVar%, * or ? wildcard, relative path \cr
#' Mac: ~ $HOME  --> /Users/jerry \cr
#' Windows: ~  --> C:\\Users\\Jerry\\Documents \cr
#' Mac environment variable not (fully) supported (because it cannot load .bash_profile--check Sys.getenv()
#' for a list of available variables)
#' @examples
#' ez.fp('%WINAPPS%/RStudio')
#' @export
ez.fullpath = function(path) {
    # resolve $EnvVar (Unix-style) and %WinEnvVar%
    for (pattern in c('\\$(\\w+)', '%(\\w+)%')) {
        found = stringr::str_match_all(path, pattern)[[1]]
        for (i in seq_len(nrow(found))) {
            path = gsub(found[i,1], Sys.getenv(found[i,2]), path, fixed=TRUE)
        }
    }

    # resolve ~
    path = path.expand(path)

    # resolve wildcard
    has_wildcard = grepl("\\*|\\?", path)
    if (has_wildcard) {path = Sys.glob(path)}

    # the path may be a file about to be written
    return(normalizePath(path, mustWork=FALSE))
}

#' @rdname ez.fullpath
#' @export
ez.fp = ez.fullpath

#' join path
#' @param ... parts of the path
#' @note \code{\link{file.path}} cannot handle/ignore trailing slash,
#' internally trim double+ and trailing slashes, though some OS treats multiple slashes as one
#' alternative: paste(..., sep=.Platform$file.sep)
#' @export
ez.joinpath = function(...) {
    sep = .Platform$file.sep
    result = gsub(paste0(sep,"{2,}"), sep, file.path(...), fixed=FALSE, perl=TRUE)
    result = gsub(paste0(sep,"$"), '', result, fixed=FALSE, perl=TRUE)
    return(result)
}

#' @rdname ez.joinpath
#' @export
ez.jp = ez.joinpath

#' splitpath
#' @param path path of a file
#' @examples
#' # ez.splitpath(path)
#' # returns
#' # $dir
#' # [1] "/Users/jerry/Downloads"
#'
#' # $file
#' # [1] "026999397379845a"
#'
#' # $ext
#' # '.pdf
#' @export
ez.splitpath = function(path){
    dir = dirname(path)
    file = basename(path)
    # file = strsplit(file, "\\.")[[1]][1]
    file = tools::file_path_sans_ext(file)
    # ext = tools::file_ext(path)  # does not have . i.e., 'pdf' instead of '.pdf'
    ext = substring(basename(path),nchar(file)+1)  # substring to extract ext, see ?substring
    return(list(dir=dir, file=file, ext=ext))
}

#' @rdname ez.splitpath
#' @export
ez.sp = ez.splitpath

#' parentdir
#' @param path a path
#' @export
ez.parentdir = function(path){dirname(path)}

#' @rdname ez.parentdir
#' @export
ez.pr = ez.parentdir

#' alias of \code{\link{setwd}}
#' @param ... passed to \code{\link{setwd}}
#' @export
ez.cd = function(...) setwd(...)

#' cd(csd); source("shared.R")
#' @export
ez.cg = function(){
    setwd(ez.csd())
    tryCatch({
        source('shared.R')
        },
        error=function(e) {},
        warning = function(w) {})
    return(invisible(NULL))
}

#' @rdname ez.cg
#' @export
ez.go = ez.cg

#' alias of \code{\link{getwd}}
#' @param ... passed to \code{\link{getwd}}
#' @export
ez.cwd = function(...) getwd(...)

#' alias of \code{\link{getwd}}
#' @param ... passed to \code{\link{getwd}}
#' @export
ez.pwd = function(...) getwd(...)

#' current script file (in full path)
#' @examples
#' # works with Rscript, source() or in RStudio Run selection, RStudio Console
#' @export
ez.csf = function() {
    # http://stackoverflow.com/a/32016824/2292993
    # Rscript via command line, which writes a space as ~+~
    needle = "^--file="
    path = gsub("~+~", " ", sub(needle, "", grep(needle, commandArgs(trailingOnly = FALSE), value=TRUE)), fixed=TRUE)
    if (!length(path)) {
        frame = sys.frames()[[1]]
        # Source'd via RStudio, or via R console
        path = c(frame$fileName, frame$ofile)
        if (!length(path) && rstudioapi::isAvailable()) {
            # RStudio Run Selection, or RStudio Console
            # http://stackoverflow.com/a/35842176/2292993
            path = Filter(nzchar, c(rstudioapi::getActiveDocumentContext()$path, rstudioapi::getSourceEditorContext()$path))
        }
    }
    # '' in a terminal without a script
    if (length(path)) normalizePath(path[1]) else ''
}

#' current script dir (in full path)
#' @examples
#' # works with Rscript, source() or in RStudio Run selection
#' @export
ez.csd = function() {
    if (ez.csf()=='') return(getwd())
    return(dirname(ez.csf()))
}

#' lsd
#' @inheritParams ez.ls
#' @return a char vector with 0, 1 or more elements
#' @note if hidden=FALSE, not include .folders
#' @export
ez.lsd = function(path='.', pattern=NULL, full=FALSE, hidden=FALSE){
    result = basename(.list.dir(path, pattern, hidden, folders=TRUE))
    if (full) ez.joinpath(path,result) else result
}

# the files, or the folders, in a folder
.list.dir = function(path, pattern, hidden, folders=FALSE, recursive=FALSE) {
    # all.files--hidden files, no..--. and .. folders
    found = list.files(path=path, pattern=pattern, all.files=hidden, full.names=TRUE, recursive=recursive, no..=TRUE)
    found[dir.exists(found)==folders]
}

#' ls
#' @param path the folder
#' @param pattern a regular expression, only names that match are returned. NULL=all
#' @param full TRUE returns names with the path, FALSE the names only
#' @param hidden include names that start with a dot
#' @return a char vector with 0, 1 or more elements
#' @export
ez.ls = function(path='.', pattern=NULL, full=TRUE, hidden=FALSE){
    result = .list.dir(path, pattern, hidden)
    if (full) result else basename(result)
}

#' fls
#' @inheritParams ez.ls
#' @return a char vector with 0, 1 or more elements
#' @export
ez.fls = function(path='.', pattern=NULL, hidden=FALSE) .list.dir(path, pattern, hidden, recursive=TRUE)

#' mkdir, no warning for exisiting folder
#' @param path path of the folder, parent folders are created as well
#' @export
ez.mkdir = function(path){
    result = dir.create(path, showWarnings = FALSE, recursive = TRUE)
}

#' alias of \code{\link{file.exists}}
#' @param ... passed to \code{\link{file.exists}}
#' @export
ez.exists = function(...) file.exists(...)

#' alias of \code{\link{file.symlink}}
#' @param ... passed to \code{\link{file.symlink}}
#' @export
ez.lns = function(...) file.symlink(...)

#' remove a file, wrapper of \code{\link{unlink}}
#' @param path path of the files or folders, wildcards are allowed
#' @examples
#' # support c('a.txt','b.txt')
#' # x, a character vector with the names of the file(s) or directories to be deleted.
#' # Wildcards (normally ‘*’ and ‘?’) are allowed.
#' # 0 for success, 1 for failure.
#' @export
ez.rm = function(path){
    result = unlink(path, recursive = TRUE, force = TRUE)
}

.rn = function(from,to){
    if (!dir.exists(dirname(to))) stop("Destination parent folder does not exist")
    # both from and to are exisiting folders
    if (.is.folder.like(from) && .is.folder.like(to) && dir.exists(from) && dir.exists(to)) ez.mv(from,to) else file.rename(from,to)
    return(invisible(to))
}

.is.folder.like = function(path) nchar(tools::file_ext(path)) == 0

# creates the folder that a file goes to: to itself if folder-like, otherwise its parent
.make.target = function(to) {
    folder = if (.is.folder.like(to)) to else dirname(to)
    if (!dir.exists(folder)) dir.create(folder, recursive=TRUE)
}

#' rename
#' @param from the current path, can be several
#' @param to the new path
#' @examples
#' # support c('a.txt','b.txt'), c('d.txt','e.txt')
#' # to parent folder must exist already; otherwise error
#' # in case new name exists
#' #       if old and new both folders, move old to new as subfolder
#' #       if old and new both files, overwrite the old file with new file without prompt
#' @export
ez.rn = Vectorize(.rn, SIMPLIFY = FALSE)

.cp = function(from,to,overwrite=TRUE){
    if (!dir.exists(from)) {
        # both works file.copy('a.txt','folder'), file.copy('a.txt','folder/b.txt')
        # the former copy still has the same name 'a.txt', the latter copy new name 'b.txt'
        .make.target(to)
    } else if (!dir.exists(to)) {
        # if to exist, from becomes a subfolder of to. else copy each individual file
        dir.create(to, recursive=TRUE)
        from = list.files(from, all.files=TRUE, full.names=TRUE, no..=TRUE)
    }
    file.copy(from, to, overwrite=overwrite, recursive=dir.exists(to))
    return(invisible(to))
}

#' copy
#' @param from path of the files or folders, can be several
#' @param to the new path or the folder to put them in
#' @param overwrite overwrite existing files
#' @examples
#' # support c('a.txt','b.txt')
#' # to folder does not have to exist already
#' # e.g.,
#' # 1) both works ez.cp('a.txt','folder'), ez.cp('a.txt','folder/b.txt')
#' # the former copy still has the same name 'a.txt', the latter copy new name 'b.txt'
#' # also ez.cp(c('a.txt','b.txt'),'folder')
#' # 2) folder: ez.cp('a','b')-->if b not exists, cp contents of a to b; if b exist, a becomes subfolder of b
#' # kinda combines rn and mv
#' # 3) regular expression
#' flist <- list.files("patha", "^filea.+[.]csv$", full.names = TRUE)
#' file.copy(flist, "pathb")
#' @export
ez.cp = Vectorize(.cp, SIMPLIFY = FALSE)

.mv = function(from,to){
    .make.target(to)
    if (.is.folder.like(to)) to = ez.joinpath(to, basename(from))
    file.rename(from = from, to = to)
    return(invisible(to))
}

#' move
#' @param from path of the files or folders, can be several
#' @param to the new path or the folder to put them in
#' @examples
#' # support c('a.txt','b.txt')
#' # to parent folder does not have to exist already
#' # ez.mv('a.txt','folder'), ez.mv('a.txt','folder/a.txt'), ez.mv('a.txt','folder/b.txt')
#' ez.mv('a.txt','b.txt') # essentially rename, but recommends ez.rn('a.txt','b.txt') for consistencies
#' # ez.mv('a','b')-->get b/a, b now has a as subfolder, regardless of b exists or not
#' #                  use ez.rn('a','b') to change name a->b
#' @export
ez.mv = Vectorize(.mv, SIMPLIFY = FALSE)
