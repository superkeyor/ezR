# paths, files and folders, and what other files need to know about the system

# +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# environment, file, folder, os
# +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# options(warn=-1)  # turn off warning
# options(warn=0)  # turn back on warning

# shell.exec only exists on Windows
.shell.exec = function(f) shell.exec(f)

#' open a file or folder with its default program, eg, xlsx in Excel
#' @param path path of the file or folder
#' @examples
#' \dontrun{
#' ez.open("result.xlsx")
#' ez.open(".")    # the current folder in Finder or Explorer
#' }
#' @seealso \code{\link{browseURL}}, which also opens web pages
#' @export
ez.open = function(path) {
    # https://stackoverflow.com/a/10969105/2292993
    f=ez.fullpath(path)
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
            ez.run(paste(shQuote('open'), shQuote(f)), wait = FALSE, ignore.stderr = TRUE)
        } else {
            ## Linux
            ez.run(paste(shQuote('/usr/bin/xdg-open'), shQuote(f)), #nolint
                   wait = FALSE,
                   ignore.stdout = TRUE)
        }
    }
}

#' full path of a file or folder, with ~, variables and wildcards filled in
#' @param path a path, which does not have to exist. It can have ~, $HOME, \%VARIABLE\%, the wildcards * and ?, and can be relative to the current folder
#' @return the full path. Several for a wildcard that fits several files
#' @note ~ is /Users/jerry on a Mac, but C:\\Users\\Jerry\\Documents on Windows.
#' \cr RStudio on a Mac does not know variables that are set in .bash_profile, see Sys.getenv() for those it knows. An unknown variable stays as it is
#' @examples
#' ez.fp('~')
#' ez.fp('$HOME/Downloads')
#' ez.fp('%WINAPPS%/RStudio')
#' @export
ez.fullpath = function(path) {
    path = .expand(path)

    # resolve wildcard, a file with exactly this name comes first
    if (grepl("[*?]", path) && !file.exists(path)) path = Sys.glob(path)

    # the path may be a file about to be written
    return(normalizePath(path, mustWork=FALSE))
}

#' @rdname ez.fullpath
#' @export
ez.fp = ez.fullpath

#' join parts of a path with /
#' @param ... parts of the path, as they are: a relative path stays relative, and a slash at the end stays
#' @note a slash at the start of a later part is ignored, and double slashes become one
#' @examples
#' ez.joinpath("data/", "/raw", "a.csv")    # "data/raw/a.csv"
#' @export
ez.joinpath = function(...) {
    # not at the start: //server/folder on Windows, where file.path also drops the slash at the end
    gsub("(?<=.)/{2,}", "/", paste(..., sep="/"), perl=TRUE)
}

#' @rdname ez.joinpath
#' @export
ez.jp = ez.joinpath

#' split a path into folder, name and extension
#' @param path path of a file, can be several
#' @return list(dir, file, ext): the folder as a full path, the name without extension, the extension with its dot
#' @examples
#' ez.splitpath("/Users/jerry/Downloads/report.pdf")   # "/Users/jerry/Downloads", "report", ".pdf"
#' @export
ez.splitpath = function(path){
    name = basename(path)
    ext = .file.ext(name)
    return(list(dir=ez.parentdir(path), file=substring(name, 1, nchar(name)-nchar(ext)), ext=ext))
}

#' @rdname ez.splitpath
#' @export
ez.sp = ez.splitpath

# the extension with its dot, or "". The dot at the start of a hidden file does not count
.file.ext = function(path) {
    name = sub("^\\.+", "", basename(path))
    ifelse(grepl(".", name, fixed=TRUE), sub("^.*\\.", ".", name), "")
}

#' the folder that contains a file or folder, as a full path
#' @param path a path, can be several
#' @export
ez.parentdir = function(path) dirname(.absolute(path))

#' @rdname ez.parentdir
#' @export
ez.pr = ez.parentdir

#' change the current folder
#' @param path the folder. NULL=the folder of the running script, as ez.cd(ez.csd())
#' @return the folder before, invisibly
#' @export
ez.cd = function(path=NULL) setwd(if (is.null(path)) ez.csd() else .one.path(path))

# reads the address bar of xplorer2, without keys or the clipboard. No double quotes in here, they would need escaping
.xplorer2 = "
$ErrorActionPreference = 'Stop'
[Console]::OutputEncoding = [Text.Encoding]::UTF8
$code = '[DllImport(~user32.dll~, CharSet=CharSet.Unicode)] public static extern IntPtr FindWindowEx(IntPtr parent, IntPtr after, string kind, string title);
[DllImport(~user32.dll~, CharSet=CharSet.Unicode)] public static extern IntPtr SendMessage(IntPtr window, uint message, IntPtr size, System.Text.StringBuilder text);'
$api = Add-Type -PassThru -Namespace Ez -Name Api -MemberDefinition $code.Replace('~', [string][char]34)
function Find-Folder($parent) {
    $child = [IntPtr]::Zero
    while (($child = $api::FindWindowEx($parent, $child, [NullString]::Value, [NullString]::Value)) -ne [IntPtr]::Zero) {
        $text = New-Object Text.StringBuilder 32768
        [void]$api::SendMessage($child, 13, [IntPtr]32768, $text)
        if ([IO.Path]::IsPathRooted($text) -and [IO.Directory]::Exists($text)) { return [string]$text }
        $found = Find-Folder $child
        if ($found) { return $found }
    }
}
$window = Get-Process xplorer2* | Where-Object MainWindowHandle -ne 0 | Select-Object -First 1
if ($window) { Find-Folder $window.MainWindowHandle }
"

# the folder that the file manager shows, or ""
.front.folder = function() {
    found = suppressWarnings(switch(ez.getos(),
        Darwin = system2("osascript", c("-e", shQuote('tell application "Finder" to return the POSIX path of (target of window 1 as alias)')), stdout=TRUE, stderr=FALSE),
        Windows = system2("powershell", c("-NoProfile", "-Command", shQuote(.xplorer2)), stdout=TRUE, stderr=FALSE),
        stop("ez.cf works on macOS and Windows only")))
    c(enc2native(`Encoding<-`(found, "UTF-8")), "")[1]
}

#' change the current folder to the one in the front window of Finder, or of xplorer2 on Windows
#' @return the folder before, invisibly
#' @export
ez.cf = function() {
    folder = .front.folder()
    if (!dir.exists(folder)) stop("No folder is open in ", if (ez.getos()=="Windows") "xplorer2" else "Finder")
    old = setwd(folder)
    cat("Start working in", getwd(), "\n")
    return(invisible(old))
}

#' go to the folder of the running script and run shared.R there, if it exists
#' @details The same as ez.cd(); source("shared.R"). No message if shared.R is missing, but also not if it has an error.
#' @seealso \code{\link{ez.cd}}
#' @export
ez.go = function(){
    ez.cd()
    tryCatch({
        source('shared.R')
        },
        error=function(e) {},
        warning = function(w) {})
    return(invisible(NULL))
}

#' path of the current folder, same as \code{\link{getwd}}
#' @param ... passed to \code{\link{getwd}}
#' @seealso \code{\link{ez.cd}} to change it, \code{\link{ez.csd}} for the folder of the script
#' @export
ez.cwd = function(...) getwd(...)

#' @rdname ez.cwd
#' @export
ez.pwd = function(...) getwd(...)

#' full path of the script that is running, or open in RStudio
#' @details Works with Rscript, source(), and Run or the console in RStudio.
#' @return the path, or '' in a terminal without a script
#' @seealso \code{\link{ez.csd}} for its folder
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

#' folder of the script that is running, or open in RStudio
#' @details Works with Rscript, source(), and Run or the console in RStudio.
#' @return the full path of the folder, or the current folder without a script
#' @seealso \code{\link{ez.csf}} for the script itself, \code{\link{ez.cd}} to go there
#' @export
ez.csd = function() {
    if (ez.csf()=='') return(getwd())
    return(dirname(ez.csf()))
}

# all names in a folder that fit. Shared by ez.ls, ez.lsd and ez.fls
.search = function(pattern, folder, regex, hidden, folders=FALSE, deep=FALSE) {
    start = .absolute(folder)
    if (!dir.exists(start)) stop("The second argument is a folder, and there is no folder ", start, ". For a regular expression, write ez.ls(regex=...)")
    pattern = .expand(pattern)
    whole = if (.is.absolute(pattern)) pattern else .in.folder(start, pattern)
    if (dir.exists(whole)) {
        start = .absolute(whole); pattern = "*"
    } else {
        start = .one.path(dirname(whole)); pattern = basename(whole)
        if (!dir.exists(start)) stop("There is no folder ", start)
    }
    # as in the shell
    hidden = hidden || startsWith(pattern, ".")
    walk = function(dir) {
        names = list.files(dir, all.files=TRUE, no..=TRUE)
        if (!hidden) names = names[!startsWith(names, ".")]
        paths = .in.folder(dir, names)
        inner = dir.exists(paths)
        here = paths[if (folders) inner else !inner & file.exists(paths)]
        # a link to a folder could lead back to where we are
        if (deep) c(here, unlist(lapply(paths[inner & !.is.link(paths)], walk))) else here
    }
    found = walk(start)
    fits = if (.is.there(.in.folder(start, pattern))) basename(found)==pattern else grepl(.wildcard(pattern), basename(found), perl=TRUE)
    if (!is.null(regex)) fits = fits & grepl(regex, basename(found), perl=TRUE)
    sort(as.character(found[fits]), method="radix")
}

# a wildcard as a regular expression: * ? [abc] [!abc]
.wildcard = function(pattern) {
    pattern = gsub("([\\\\.+^$(){}|])", "\\\\\\1", pattern)
    pattern = if (grepl("\\[.+\\]", pattern)) gsub("[!", "[^", pattern, fixed=TRUE) else gsub("([][])", "\\\\\\1", pattern)
    paste0("^", gsub("?", ".", gsub("*", ".*", pattern, fixed=TRUE), fixed=TRUE), "$")
}

#' list the files in a folder, without its folders
#' @param pattern names to list, with the wildcards * and ?. Can include the folder. A folder alone lists what is in it
#' @param folder the folder
#' @param regex a regular expression, only names that match are returned. NULL=all
#' @param full TRUE returns full paths, FALSE the names only
#' @param hidden include names that start with a dot
#' @return a char vector with 0, 1 or more elements, sorted by name
#' @note Nothing found gives an empty vector, also for a misspelled folder: ez.ls("Downlods") looks for a file with that name.
#' ez.ls(folder="Downlods") is an error.
#' @examples
#' \dontrun{
#' ez.ls()                          # all files in the current folder
#' ez.ls("*.csv")                   # in the current folder
#' ez.ls("*.csv", "~/Downloads")    # in another folder, the same as ez.ls("~/Downloads/*.csv")
#' ez.ls("~/Downloads")             # all files in it
#' ez.ls(regex="^Class_.*xlsx$")    # names that match a regular expression
#' ez.ls("~/Downloads", regex="csv$")   # in another folder
#' }
#' @seealso \code{\link{ez.lsd}} for the folders, \code{\link{ez.fls}} for the files in all subfolders as well
#' @export
ez.ls = function(pattern="*", folder=".", regex=NULL, full=TRUE, hidden=FALSE){
    result = .search(pattern, folder, regex, hidden)
    if (full) result else basename(result)
}

#' list the folders in a folder
#' @inheritParams ez.ls
#' @return a char vector with 0, 1 or more elements, sorted by name
#' @note by default the names only, unlike ez.ls
#' @seealso \code{\link{ez.ls}} for the files
#' @export
ez.lsd = function(pattern="*", folder=".", regex=NULL, full=FALSE, hidden=FALSE){
    result = .search(pattern, folder, regex, hidden, folders=TRUE)
    if (full) result else basename(result)
}

#' list the files in a folder and all its subfolders
#' @inheritParams ez.ls
#' @return a char vector with 0, 1 or more full paths, sorted by name
#' @examples
#' \dontrun{
#' ez.fls("*.csv", "~/Downloads")
#' }
#' @seealso \code{\link{ez.ls}} for one folder only
#' @export
ez.fls = function(pattern="*", folder=".", regex=NULL, hidden=FALSE) .search(pattern, folder, regex, hidden, deep=TRUE)

# $VAR, %VAR% and ~ replaced. An unknown variable stays as it is: "$X/*" must never become "/*"
.expand = function(path) {
    for (pattern in c('\\$(\\w+)', '%(\\w+)%')) {
        found = stringr::str_match_all(path, pattern)[[1]]
        for (i in seq_len(nrow(found))) {
            value = Sys.getenv(found[i,2], NA)
            if (!is.na(value)) path = gsub(found[i,1], value, path, fixed=TRUE)
        }
    }
    path.expand(path)
}

.is.absolute = function(path) grepl(if (.Platform$OS.type=="windows") "^([A-Za-z]:)?[/\\\\]" else "^/", path)

.in.folder = function(folder, name) if (length(name)) paste0(sub("/$", "", folder), "/", name) else character()

# full paths, without resolving links: normalizePath would give the target, and ez.rm would delete that
.absolute = function(path) {
    if (!is.character(path) || anyNA(path)) stop("A path must be text")
    vapply(path, function(p) {
        p = .expand(p)
        if (!.is.absolute(p)) p = .in.folder(getwd(), p)
        if (.Platform$OS.type=="windows") p = gsub("\\", "/", p, fixed=TRUE)
        root = regmatches(p, regexpr("^([A-Za-z]:|/)?/", p))
        parts = character()
        for (part in strsplit(substring(p, nchar(root)+1), "/+")[[1]]) {
            if (part=="..") parts = utils::head(parts, -1) else if (!part %in% c("", ".")) parts = c(parts, part)
        }
        paste0(root, paste(parts, collapse="/"))
    }, "", USE.NAMES=FALSE)
}

.is.link = function(path) {
    target = Sys.readlink(path)
    !is.na(target) & nzchar(target)
}

# also TRUE for a link whose target is gone
.is.there = function(path) file.exists(path) | .is.link(path)

# the existing items for paths and wildcards, in order and only once. An exact name comes before a wildcard.
# An empty name, and a wildcard without a match, give nothing. Any other missing name is an error if required
.existing = function(path, required=TRUE) {
    found = lapply(path[nzchar(path)], function(p) {
        full = .absolute(p)
        if (.is.there(full)) return(full)
        # brackets alone are no wildcard: "a[1].txt" must never mean a1.txt
        if (grepl("[*?]", full)) return(gsub("\\", "/", Sys.glob(full), fixed=TRUE))
        if (required) stop("There is no file or folder ", full, call.=FALSE)
    })
    unique(as.character(unlist(found)))
}

# a path that must mean one item
.one.path = function(path) {
    full = .absolute(path)
    found = if (all(.is.there(full)) || !any(grepl("[*?]", full))) full else .existing(path)
    if (length(found)!=1) stop("The path must mean one item, not ", length(found))
    found
}

#' create a folder, with its parent folders. Nothing happens if it exists
#' @param path path of the folder, can be several
#' @return the full paths, invisibly
#' @export
ez.mkdir = function(path){
    path = .absolute(path)
    for (folder in path[!dir.exists(path)]) {
        if (.is.there(folder)) stop("A file has this name: ", folder)
        if (!dir.create(folder, showWarnings=FALSE, recursive=TRUE) && !dir.exists(folder)) stop("Cannot create ", folder)
    }
    return(invisible(path))
}

#' check whether files or folders exist
#' @param path path of the files or folders, wildcards are allowed
#' @return TRUE or FALSE for each path
#' @export
ez.exists = function(path) vapply(path, function(p) length(.existing(p, required=FALSE)) > 0, NA, USE.NAMES=FALSE)

#' make a symbolic link to a file or folder
#' @description If dest is a folder, the link goes inside, as with ln -s.
#' @param src what to link to, must exist. Can be several, if dest is a folder
#' @param dest the new link, or an existing folder
#' @return the full paths of the links, invisibly
#' @note Windows needs a special right for links
#' @export
ez.lns = function(src, dest) {
    src = .existing(src)
    dest = .absolute(dest)
    if (dir.exists(dest)) dest = .in.folder(dest, basename(src))
    else if (length(src) > 1) stop("There is no folder ", dest)
    if (!length(src)) return(invisible(character()))
    if (any(there <- .is.there(dest))) stop("This exists already: ", dest[there][1])
    if (!all(file.symlink(src, dest))) stop("Cannot create the link ", dest[1])
    return(invisible(dest))
}

#' delete files and folders for good, without asking
#' @param path path of the files or folders, can be several, wildcards are allowed
#' @return the full paths of what was deleted, invisibly
#' @note What does not exist is ignored. A name that exists exactly as written comes before a wildcard.
#' Of a link, only the link is deleted, not what it points to.
#' @examples
#' \dontrun{
#' ez.rm(c('a.txt','b.txt'))
#' ez.rm('results/*.csv')
#' }
#' @export
ez.rm = function(path){
    path = .existing(path, required=FALSE)
    for (item in path) if (unlink(item, recursive=TRUE, force=TRUE, expand=FALSE)!=0 || .is.there(item)) stop("Cannot delete ", item)
    return(invisible(path))
}

.ends.with.slash = function(path) grepl(if (.Platform$OS.type=="windows") "[/\\\\]$" else "/$", path)

# whether the destination means a folder. The first rule that fits counts:
# 1. It ends with a slash. 2. It exists as a folder or a file.
# 3. It is new: a folder for several sources or a folder, and for a name without extension
.means.folder = function(src, dest) {
    full = .absolute(dest)
    several = length(src) > 1
    if (dir.exists(full)) return(TRUE)
    if (.is.there(full)) {
        if (.ends.with.slash(dest) || several || dir.exists(src[1])) stop("This must be a folder, but it is a file: ", full, call.=FALSE)
        return(FALSE)
    }
    if (.ends.with.slash(dest)) return(TRUE)
    ext = nzchar(.file.ext(full))
    if (several && ext && !all(dir.exists(src)))
        stop(length(src), " sources need a folder, not one file name: ", full, ". End it with / if it is a folder.", call.=FALSE)
    several || dir.exists(src[1]) || !ext
}

# every src and dest of ez.cp or ez.mv, after all checks, so that an error changes nothing
.pairs = function(src, dest, copying) {
    if (length(dest) > 1) {
        if (length(src)==1) src = rep(src, length(dest))
        if (length(src)!=length(dest)) stop("src and dest must have the same length", call.=FALSE)
        return(do.call(rbind, Map(.pairs, src, dest, copying, USE.NAMES=FALSE)))
    }
    items = .existing(src)
    if (!length(items) || !length(dest) || !nzchar(dest)) return(data.frame(src=character(), dest=character()))
    full = .absolute(dest)
    # "*" also matches the destination itself
    if (length(items) > 1) items = items[items!=full | items %in% .absolute(src)]
    into = .means.folder(items, dest)
    # ez.cp("a", "b") makes b a copy of a, and ez.mv("a", "b") renames a to b
    whole = into && length(items)==1 && dir.exists(items[1]) && !dir.exists(full) && !.ends.with.slash(dest)
    target = if (into && !whole) .in.folder(full, basename(items)) else rep(full, length(items))
    if (anyDuplicated(target)) stop("Several sources have the same name: ", paste(items, collapse=", "), call.=FALSE)
    real = function(path) normalizePath(path, winslash="/", mustWork=FALSE)
    for (i in seq_along(items)) {
        folder = dir.exists(items[i]) && !.is.link(items[i])
        # the target may be new, then the nearest folder that exists counts
        near = target[i]
        while (!.is.there(near) && dirname(near)!=near) near = dirname(near)
        if (folder && startsWith(paste0(sub("/$", "", real(near)), "/"), paste0(real(items[i]), "/"))) stop("A folder cannot go into itself: ", items[i], call.=FALSE)
        if (into && .is.there(target[i]) && (folder || dir.exists(target[i]) || !copying)) stop("This exists already: ", target[i], call.=FALSE)
        if (copying && file.exists(target[i]) && real(items[i])==real(target[i])) stop("This is the same file: ", items[i], call.=FALSE)
    }
    data.frame(src=items, dest=target)
}

.copy = function(src, dest) {
    if (dir.exists(src)) {
        dir.create(dest)
        inside = list.files(src, all.files=TRUE, full.names=TRUE, no..=TRUE)
        done = !length(inside) || all(file.copy(inside, dest, recursive=TRUE))
    } else done = file.copy(src, dest, overwrite=TRUE)
    if (!done) stop("Cannot copy everything from ", src, " to ", dest, call.=FALSE)
}

.move = function(src, dest) {
    if (suppressWarnings(file.rename(src, dest))) return()
    # to another disk
    if (.is.link(src)) {
        if (.is.there(dest)) unlink(dest, expand=FALSE)
        if (!file.symlink(Sys.readlink(src), dest)) stop("Cannot move ", src, " to ", dest, call.=FALSE)
    } else .copy(src, dest)
    ez.rm(src)
}

#' rename a file or folder
#' @param src the current path, can be several
#' @param dest the new path, as many as src
#' @return the full paths of the new names, invisibly
#' @note If dest is an existing folder, src moves into it. If it is an existing file, the file is replaced.
#' A name that does not exist is an error, and so is a new name in a folder that does not exist.
#' @examples
#' \dontrun{
#' ez.rn('a.txt', 'b.txt')
#' ez.rn(c('a.txt','b.txt'), c('d.txt','e.txt'))
#' }
#' @export
ez.rn = function(src, dest) {
    if (length(dest) > 1) {
        if (length(src)!=length(dest)) stop("src and dest must have the same length")
    } else {
        src = .existing(src)
        dest = rep(dest, length(src))
    }
    steps = do.call(rbind, Map(function(one, other) {
        other = .absolute(other)
        do.call(rbind, lapply(.existing(one), function(item) {
            if (item==other) stop("This is the same name: ", other, call.=FALSE)
            # a to A, where upper and lower case are the same
            if (dir.exists(other) && normalizePath(item)!=normalizePath(other)) return(.pairs(item, other, copying=FALSE))
            if (!dir.exists(dirname(other))) stop("There is no parent folder ", dirname(other), call.=FALSE)
            data.frame(src=item, dest=other)
        }))
    }, src, dest))
    if (anyDuplicated(steps$dest)) stop("Cannot rename ", nrow(steps), " items to one name: ", steps$dest[1])
    for (i in seq_len(NROW(steps))) if (!file.rename(steps$src[i], steps$dest[i])) stop("Cannot rename ", steps$src[i], " to ", steps$dest[i])
    return(invisible(as.character(steps$dest)))
}

#' copy files and folders
#' @details
#' \tabular{lll}{
#'   \tab b is new \tab b is a folder \cr
#'   ez.cp("a.txt","b") \tab b/a.txt \tab b/a.txt \cr
#'   ez.cp("a.txt","b.txt") \tab b.txt, an existing file is replaced \tab \cr
#'   ez.cp("a","b"), a is a folder \tab b is a copy of a \tab b/a \cr
#'   ez.cp("a","b/"), a is a folder \tab b/a \tab b/a \cr
#' }
#' Several sources need a folder. Two vectors of the same length pair up.
#'
#' Missing folders are made. End the name of a new folder with / if it has a dot, eg, "v1.2/".
#'
#' A source that does not exist is an error, and so is a folder that is there already: folders are never merged.
#' All checks come first, so that such an error changes nothing.
#' @param src path of the files or folders, can be several, wildcards are allowed
#' @param dest the new path or the folder to put them in
#' @param overwrite FALSE leaves out files that exist already
#' @return the full paths of the copies, invisibly
#' @examples
#' \dontrun{
#' ez.cp('a.txt', 'folder')                # folder/a.txt
#' ez.cp('a.txt', 'folder/b.txt')          # folder/b.txt
#' ez.cp(c('a.txt','b.txt'), 'folder')
#' ez.cp(ez.ls(regex='^a.+[.]csv$'), 'folder')
#' }
#' @export
ez.cp = function(src, dest, overwrite=TRUE) {
    steps = .pairs(src, dest, copying=TRUE)
    if (!overwrite) steps = steps[!.is.there(steps$dest), ]
    ez.mkdir(unique(dirname(steps$dest)))
    for (i in seq_len(nrow(steps))) .copy(steps$src[i], steps$dest[i])
    return(invisible(steps$dest))
}

#' move files and folders
#' @details
#' \tabular{lll}{
#'   \tab b is new \tab b is a folder \cr
#'   ez.mv("a.txt","b") \tab b/a.txt \tab b/a.txt, an error if it exists \cr
#'   ez.mv("a.txt","b.txt") \tab b.txt, an existing file is replaced \tab \cr
#'   ez.mv("a","b"), a is a folder \tab a becomes b \tab b/a \cr
#'   ez.mv("a","b/"), a is a folder \tab b/a \tab b/a \cr
#' }
#' All else is as in \code{\link{ez.cp}}.
#' @inheritParams ez.cp
#' @return the full new paths, invisibly
#' @examples
#' \dontrun{
#' ez.mv('a.txt', 'folder')                # folder/a.txt
#' ez.mv('a.txt', 'folder/b.txt')          # folder/b.txt
#' ez.mv(c('a.txt','b.txt'), 'folder')
#' }
#' @export
ez.mv = function(src, dest) {
    steps = .pairs(src, dest, copying=FALSE)
    ez.mkdir(unique(dirname(steps$dest)))
    for (i in seq_len(nrow(steps))) .move(steps$src[i], steps$dest[i])
    return(invisible(steps$dest))
}

#' run a command in the shell, wrapper of \code{\link{system}}
#' @param cmd the command, one text
#' @param ... passed to \code{\link{system}}, eg, intern=TRUE to return what it prints
#' @examples
#' ez.run("echo hello")
#' @export
ez.run = function(cmd, ...) system(cmd, ...)

#' name of the operating system
#' @return 'Darwin' (macOS), 'Linux' or 'Windows'
#' @examples
#' if (ez.getos()=='Darwin') cat('this is a Mac')
#' @export
ez.getos = function(){
    # https://stackoverflow.com/a/40212214/2292993
    # consistent with python: Darwin, Linux, Windows
    Sys.info()[['sysname']]
}
