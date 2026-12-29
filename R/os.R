# environment, packages, repositories, system, notification

#' stop with an error message, same as \code{\link{stop}}, but without the call in the message
#' @param ... passed to \code{\link{stop}}
#' @param call. whether the call is part of the error message
#' @export
ez.error = function(..., call.=FALSE) stop(..., call.=call.)

#' run code again if it fails, up to a number of times, eg, for a download
#' @param expr the code to run, not quoted. Several lines go into braces
#' @param times how many times to try in total
#' @param pause seconds to wait between attempts
#' @param print2scr print the error of each failed attempt
#' @param is.error a function that tells whether the result is an error, eg, function(x) is.null(x). By default only a real error is one
#' @return the result of the code. An error if the last attempt fails as well
#' @examples
#' \dontrun{
#' d = ez.retry(read.csv("https://example.com/data.csv"), times=10, pause=2)
#' }
#' @seealso \code{\link{try}}, \code{\link[purrr]{insistently}}
#' @export
ez.retry = function(expr, times=5, pause=3, print2scr=FALSE, is.error=function(x) "try-error" %in% class(x)) {
    # https://stackoverflow.com/a/26973761/2292993
    # the code itself, because R runs an argument only once and then remembers its value
    code = substitute(expr); env = parent.frame()
    run = function() try(eval(eval(code, env), env))
    attempts = 0
    retval = run()
    while (is.error(retval)) {
        attempts = attempts + 1
        if (attempts >= times) {
            if (print2scr){
                msg = sprintf("Failed, too many retries [[%s]]", utils::capture.output(str(retval)))
            } else {
                msg = sprintf("Failed, too many retries.")
            }
            # futile.logger::flog.fatal(msg)
            stop(msg)
        } else {
            if (print2scr){
                msg = sprintf("retry: error in attempt %i/%i [[%s]]", attempts, times,
                                                    utils::capture.output(str(retval)))
            } else {
                msg = sprintf("retry: error in attempt %i/%i", attempts, times)
            }
            # futile.logger::flog.error(msg)
            # warning(msg)
            message(msg)
        }
        if (pause > 0) Sys.sleep(pause)
        retval = run()
    }
    return(retval)
}

#' quit R at once, without saving the workspace and without asking
#' @export
exit = function() { q("no") }

# on can be TRUE/FALSE or 1/0
.is.on = function(on) {
    if (!(length(on)==1 && on %in% c(0,1))) stop('on is TRUE or FALSE, 1 or 0, not ', paste(deparse(on),collapse=' '), call.=FALSE)
    on==1
}

#' switch debug mode on or off, or show it: whether \code{\link{ez.vx}} opens Excel
#' @details Sets the option 'debug' until R is closed. If it was never set, debug mode is on in an interactive session and off in a script.
#' @param on TRUE or 1=on, FALSE or 0=off, NULL=show the current mode
#' @return for on=NULL, TRUE or FALSE, invisibly. Otherwise nothing
#' @examples
#' ez.debug(FALSE)    # Excel does not open any more
#' ez.debug()
#' @export
ez.debug = function(on=NULL) {
    if (is.null(on)) {
        opt = getOption('debug')
        if (is.null(opt)) {ez.pprint(sprintf('Debug Mode Status: Unset, As %s', if (interactive()) 'ON' else 'OFF')); opt=interactive()}
        else if (opt==TRUE) ez.pprint('Debug Mode Status: ON')
        else if (opt==FALSE) ez.pprint('Debug Mode Status: OFF')
        return(invisible(opt))
    }
    if (.is.on(on)) {options(debug=TRUE); ez.pprint('Set Debug Mode to ON')}
    else {options(debug=FALSE); ez.pprint('Set Debug Mode to OFF')}
    return(invisible(NULL))
}

#' turn warnings into errors, or back, to find where a warning comes from
#' @details Sets the option 'warn': 2 (each warning is an error) for on, and 1 (warnings are shown at once) for off.
#' @param on TRUE or 1=on, FALSE or 0=off, NULL=show the current mode
#' @param print2scr print the mode
#' @return the mode before the change, or the current one for on=NULL, invisibly: TRUE=on, FALSE=off
#' @examples
#' ez.warn(TRUE)
#' ez.warn(FALSE)
#' @export
ez.warn = function(on=NULL,print2scr=TRUE) {
    opt = getOption('warn')

    if (is.null(on)) {
        if (is.null(opt) & print2scr) ez.pprint('Warn Error Mode Status: Not set yet')
        else if (opt==2 & print2scr) ez.pprint('Warn Error Mode Status: On')
        else if (opt<2 & print2scr) ez.pprint('Warn Error Mode Status: Off')
    }
    else if (.is.on(on)) {
        options(warn=2)
        if (print2scr) ez.pprint('Warn Error Mode Status: On')}
    else {
        options(warn=1)
        if (print2scr) ez.pprint('Warn Error Mode Status: Off')}

    if (is.null(opt)) return(invisible(NULL))
    else return(invisible(opt>=2))
}

#' show or set the repository that packages are installed from
#' @param repo NULL shows the current one, otherwise until R is closed:
#' \cr 'default': standard CRAN, https://cloud.r-project.org
#' \cr 'latest': https://packagemanager.posit.co/cran/latest
#' \cr a date like '2024-01-15': CRAN as it was on this day, https://packagemanager.posit.co/cran/2024-01-15
#' \cr 'pinned': the date with which this version of ezR was tested
#' @return nothing
#' @examples
#' ez.repo()
#' \dontrun{
#' ez.repo('pinned')
#' }
#' @seealso \code{\link{ez.install}}, whose repo is for one call only
#' @export
ez.repo = function(repo=NULL){
    if (is.null(repo)) {
        message(sprintf('The current repository is: %s\n',unname(getOption("repos"))))
        return(invisible(NULL))
    }

    if (repo=='pinned') repo = utils::packageDescription('ezR')[['Config/ezR/cran-snapshot']]
    if (repo=='default') {
        options(repos = c(CRAN = 'https://cloud.r-project.org'))
    } else {
        options(repos = c(CRAN = sprintf('https://packagemanager.posit.co/cran/%s',repo)))
    }
    cat(sprintf('The repository now set to: %s\n',unname(getOption("repos"))))
    return(invisible(NULL))
}

#' find the first CRAN snapshot date that has a binary build of a package for this OS and R version
#' @description steps through Posit Package Manager CRAN snapshot dates (start, start + by, ...)
#'   until one whose binary index (current OS and current R minor version) contains the package,
#'   then, if refine=TRUE, searches back between the last date without the binary and that date
#'   (bisection, a handful of requests) to find the very first day the binary appears
#' @param package package name, e.g. "XML"
#' @param start first snapshot date to try, default 2023-12-21 (2023/12/21 also works)
#' @param end last date to try, default today
#' @param by step between dates, default "1 month"
#' @param version optional, require this exact version, e.g. "3.99-0.16", NULL=any version
#' @param refine TRUE to find the first day the binary appears, FALSE to stop at the first hit of the scan
#' @param install TRUE to install the binary from the snapshot that was found (the earliest date if refine=TRUE)
#' @param base base url of the Posit Package Manager CRAN repo
#' @param print2scr print one line per date tried
#' @return invisible list (package, version, date, repo, cmd, scan_date, platform, rversion), NULL if none found.
#'   date is the earliest date found, scan_date is the date where the monthly scan first hit,
#'   cmd is the install.packages command for that snapshot, it is also printed.
#' @note works for macOS and Windows, where CRAN-style binaries exist. Snapshots exist on
#'   business days only, Posit falls back to the nearest snapshot for other dates, so the
#'   result is accurate to a business day. Bisection assumes the binary does not come and go
#'   between the last miss and the first hit. If the very first date tried already has the binary,
#'   nothing earlier is checked, lower start to look further back.
#' @examples
#' \dontrun{
#' ez.findbin("XML")
#' ez.findbin("XML", version="3.99-0.16", install=TRUE)
#' ez.findbin("XML", refine=FALSE)
#' }
#' @export
ez.findbin = function(package, start="2023-12-21", end=Sys.Date(), by="1 month",
                       version=NULL, refine=TRUE, install=FALSE,
                       base="https://packagemanager.posit.co/cran", print2scr=TRUE){

    if (.Platform$pkgType=="source"){
        stop('this OS has no CRAN-style binary packages (pkgType is "source"), use macOS or Windows')
    }
    start = as.Date(start)
    end = as.Date(end)
    if (start>end) stop('start date is after end date')

    dates = format(seq(start, end, by=by))
    rver = paste(R.version$major, R.version$minor, sep=".")

    # check one snapshot date, returns list(found, version, repo)
    check = function(d){
        repo = paste0(base, "/", d)
        # binary index for the current OS and R minor version, a date without one gives an error
        ap = tryCatch(
            suppressWarnings(utils::available.packages(utils::contrib.url(repo, type="binary"))),
            error=function(e) NULL)

        has = !is.null(ap) && package %in% rownames(ap)
        ver = if (has) unname(ap[package,"Version"]) else NA_character_
        found = has && (is.null(version) || ver==version)

        if (print2scr){
            msg = if (found) paste('FOUND', package, ver)
                  else if (has) paste('binary is', ver, 'not', version)
                  else if (is.null(ap)) 'no binary index'
                  else 'package not in binary index'
            cat(d, ':', msg, '\n')
        }
        return(list(found=found, version=ver, repo=repo))
    }

    prev = NULL   # last scan date without the binary
    for (d in dates){
        r = check(d)
        if (!r$found){
            prev = as.Date(d)
            next
        }

        hi = as.Date(d)   # earliest date known to have the binary
        if (refine){
            if (is.null(prev)){
                if (print2scr) cat('binary already present on the first date tried, lower start to look earlier\n')
            } else {
                lo = prev   # latest date known not to have it
                if (print2scr) cat('refining between', format(lo), '(no) and', format(hi), '(yes)\n')
                while (as.numeric(hi-lo) > 1){
                    mid = lo + floor(as.numeric(hi-lo)/2)
                    rm = check(format(mid))
                    if (rm$found){
                        hi = mid
                        r = rm
                    } else {
                        lo = mid
                    }
                }
            }
        }

        cmd = sprintf('install.packages("%s", repos = "%s", type = "binary")', package, r$repo)
        res = list(package=package, version=r$version, date=format(hi), repo=r$repo, cmd=cmd,
                   scan_date=d, platform=.Platform$pkgType, rversion=rver)
        if (print2scr) cat('first date with binary:', res$date, package, res$version, '\n')
        # always print the command to install this binary
        cat(cmd, '\n')
        if (install) utils::install.packages(package, repos=r$repo, type="binary")
        return(invisible(res))
    }

    message('no binary of ', package, if (!is.null(version)) paste0(' ', version), ' found for R ', rver,
            ' on ', .Platform$pkgType, ' between ', format(start), ' and ', format(end))
    return(invisible(NULL))
}

#' show the folder (library) that packages are installed into
#' @return nothing
#' @seealso \code{\link{ez.ver}} for more information
#' @export
ez.env=function(){
    message('\n',"Using library: ", .libPaths()[1])
    return(invisible(NULL))
}

#' edit a file in Sublime Text, by default the script that is open or running
#' @details On macOS and Windows, if Sublime Text is installed (on Windows, version 3 in C:\\Program Files).
#' @param path path of the file, can be several. Default: the current script, see \code{\link{ez.csf}}
#' @examples
#' \dontrun{
#' sedit()
#' sedit("~/notes.txt")
#' }
#' @seealso \code{\link{profile}}, \code{\link{rprofile}} for the startup files, \code{\link{ez.edit}} for the editor of R
#' @export
sedit = function(path=ez.csf()) .sublime(path)

#' edit the startup file of the terminal in Sublime Text: ~/.bash_profile
#' @details On Windows, it opens the files of the terminal cmder instead: note.txt, user_profile.cmd and user_aliases.cmd in
#' \%WINAPPS\%/PortableApps/cmder. Needs Sublime Text, see \code{\link{sedit}}.
#' @param fitted,... a fitted model and other arguments: they are passed to \code{\link[stats]{profile}} of the stats package, which has the same name
#' @return nothing, or for a model the result of \code{\link[stats]{profile}}
#' @examples
#' \dontrun{
#' profile()
#' }
#' p = profile(nls(mpg ~ a + b*wt, mtcars, start=list(a=40, b=-5)))    # stats::profile
#' @seealso \code{\link{rprofile}} for the startup file of R, \code{\link{sedit}}
#' @export
profile = function(fitted, ...){
    if (!missing(fitted)) return(stats::profile(fitted, ...))
    if (ez.getos()=='Windows'){
        .sublime(ez.fp("%WINAPPS%/PortableApps/cmder/note.txt"), ez.fp("%WINAPPS%/PortableApps/cmder/cmder/config/user_profile.cmd"), ez.fp("%WINAPPS%/PortableApps/cmder/cmder/config/user_aliases.cmd"))
    } else {
        .sublime("~/.bash_profile")
    }
}

# opens files in Sublime Text
.sublime = function(...) {
    files = path.expand(c(...))
    if (ez.getos()=='Windows'){
        ez.run(paste(c('"C:\\Program Files\\Sublime Text 3\\subl.exe"', sprintf('"%s"',files)), collapse=' '), wait=FALSE)
    } else {
        ez.run(paste(c("open -a 'Sublime Text'", shQuote(files)), collapse=' '))
    }
    return(invisible(NULL))
}

#' edit the startup file of R in Sublime Text: ~/.Rprofile, whose code runs each time R starts
#' @details Restart R after a change. Needs Sublime Text, see \code{\link{sedit}}.
#' @examples
#' \dontrun{
#' rprofile()
#' }
#' @seealso \code{\link{profile}} for the startup file of the terminal, \code{\link{sedit}}, \code{\link{Startup}}
#' @export
rprofile = function() .sublime("~/.Rprofile")

#' run R code that is given as text, wrapper of \code{\link{eval}}
#' @param code R code as text, eg, made with sprintf()
#' @param env where the code runs and where its variables are made, by default where the function is called. If this does not work properly, try environment()
#' @return the result of the code
#' @examples
#' ez.eval('z=9')
#' z    # 9
#' @seealso \code{\link{ez.esp}}, which first fills in values
#' @export
ez.eval = function(code,env = parent.frame()){
    eval(parse(text = code),envir = env)
}

#' run R code that is given as text, after filling in the values in braces
#' @param code R code as text, values in braces are filled in as by \code{\link{ez.sprintf}}
#' @param env where the values are looked up and the code runs, by default where the function is called
#' @return the result of the code
#' @examples
#' name = "wt"
#' ez.esp('mean(mtcars${name})')    # the same as mean(mtcars$wt)
#' @seealso \code{\link{ez.eval}}
#' @export
ez.esp = function(code,env = parent.frame()){
    code = glue::glue(code,.envir=env)
    eval(parse(text = code),envir = env)
}

# runs publish.sh, an error if it fails
.publish = function(script) {
    if (system(paste('bash', script))!=0) stop('ezR was not published or not installed, see above. R is not restarted', call.=FALSE)
}

# restarts R in RStudio, which keeps the variables and the attached packages
.restart.r = function() {
    project = .uvr.project()
    asked = if (!is.null(project)) sub('^r_version = "(.*)".*', '\\1', grep('^r_version = ', readLines(file.path(project,'uvr.toml'),warn=FALSE), value=TRUE))
    if (length(asked) && asked!=getRversion()) cat(sprintf('R %s is installed now, this is %s: close RStudio and open it again\n', asked, getRversion()))
    else if (rstudioapi::isAvailable()) rstudioapi::restartSession()
    else cat('Please restart R to make the change take effect!\n')
}

#' update ezR to its newest version
#' @details What it does depends on how ezR is installed:
#' \cr on the computer of the developer (macOS with the source in ~/Dropbox/Apps/RStudio/ezR): publishes the source with publish.sh,
#' which runs all tests, commits and pushes it. If that works, R is restarted in RStudio, which keeps the variables and the attached packages
#' \cr in a library of uvr (eg, ~/uvr/rho): runs the installer of ezR, which also updates R and the packages. On Windows it prints the command to run
#' \cr otherwise: installs it from GitHub
#' \cr In the last two cases, restart R afterwards.
#' @param force skip the first way, and install from GitHub even if nothing is new
#' @return nothing
#' @export
ez.updateself = function(force=FALSE) {
    # file.exists works for folder as well
    if (ez.getos()=='Darwin' & file.exists('~/Dropbox/Apps/RStudio/ezR') & !force) {
        # system('R --vanilla CMD INSTALL --no-multiarch --with-keep.source ~/Dropbox/Apps/RStudio/ezR')
        # system('R --vanilla CMD INSTALL --no-multiarch --with-keep.source ~/Dropbox/Apps/RStudio/bzR')
        # system('R --vanilla CMD INSTALL --no-multiarch --with-keep.source ~/Dropbox/Apps/RStudio/mzR')
        .publish('~/Dropbox/Apps/RStudio/ezR/publish.sh')
        # system('bash ~/Dropbox/Apps/RStudio/bzR/publish.sh')
        # system('bash ~/Dropbox/Apps/RStudio/mzR/publish.sh')
        try(fzR::fz.reload(),silent=TRUE)
        .restart.r()
    } else if (!is.null(.uvr.project())) {
        # uvr records what is installed, so it has to do it; on Windows, packages in use cannot be replaced
        script = system.file(if (ez.getos()=='Windows') 'install.ps1' else 'install.sh', package='ezR')
        if (ez.getos()=='Windows') {
            cat('Quit R and run in a terminal:\n')
            cat(sprintf('powershell -ExecutionPolicy Bypass -File "%s" -Upgrade\n', script))
        } else {
            system(paste('bash', shQuote(script), '--upgrade'))
            cat('Please restart RStudio to make the change take effect!\n')
        }
    } else {
        detach('package:ezR',unload=TRUE)
        ez.github('superkeyor/ezR',force=force,upgrade='never')
        # library(ezR)  # not working, has to restart
        # ez.github('superkeyor/bzR',force=force)
        # ez.github('superkeyor/mzR',force=force)
        try(fzR::fz.reload(),silent=TRUE)
        cat('Please restart RStudio to make the change take effect!\n')
    }


    # system2 does not seem to work well on mac??
    # tryCatch({
    #     # seems that some errors thrown by system() cannot be caught in this way
    #     # https://stackoverflow.com/questions/25991973/suppress-system-error-with-trycatch-in-r
    #     system2('R --vanilla CMD INSTALL --no-multiarch --with-keep.source ~/Dropbox/Apps/RStudio/ezR', stdout=TRUE, stderr=TRUE)
    #     system2('R --vanilla CMD INSTALL --no-multiarch --with-keep.source ~/Dropbox/Apps/RStudio/bzR', stdout=TRUE, stderr=TRUE)
    #     system2('R --vanilla CMD INSTALL --no-multiarch --with-keep.source ~/Dropbox/Apps/RStudio/mzR', stdout=TRUE, stderr=TRUE)
    #     cat('Please restart RStudio to make the change take effect!\n')
    #     system2('killall RStudio; open -a RStudio', stdout=TRUE, stderr=TRUE)
    # }, warning = function(w) {
    #     ez.github('superkeyor/ezR')
    #     ez.github('superkeyor/bzR')
    #     ez.github('superkeyor/mzR')
    #     cat('Please restart RStudio to make the change take effect!\n')
    # }, error = function(e) {
    #     ez.github('superkeyor/ezR')
    #     ez.github('superkeyor/bzR')
    #     ez.github('superkeyor/mzR')
    #     cat('Please restart RStudio to make the change take effect!\n')
    # }
    # )

    return(invisible(NULL))
}

#' show the version and the functions of a package, or R and all installed packages
#' @param package name of the package in quotes. NULL shows the version of R, the repository, the library and all installed packages with their versions
#' @param all TRUE lists all functions of the package, FALSE only those for users (exported)
#' @examples
#' ez.ver('glue')
#' @seealso \code{\link{ez.session}} for the packages in use
#' @export
ez.ver = function(package=NULL, all = FALSE){
    if (!is.null(package)) {
        # https://github.com/trinker/pacman/blob/master/R/p_functions.R
        ns = loadNamespace(package)
        functions = if (all) ls(ns) else getNamespaceExports(ns)
        datas = suppressWarnings(utils::data(package = package)[["results"]][, 3])
        print(sort(setdiff(functions, datas)))
        cat(sprintf("%s\n%s: %s", R.version.string, package, as.character(packageVersion(package))))
    } else {
        ip = data.frame(installed.packages()[,c('Package','Version'),drop=FALSE], row.names=NULL)
        print(ip)
        print(paste0(ip$Package,collapse = ','))
        cat(sprintf("\nTotal: %d\n",nrow(ip)))

        cat("\n")
        message(R.version.string)
        message(sprintf("Repository: %s",getOption("repos")))
        message(sprintf("Library: %s",paste0(.libPaths(),collapse = '; ')))
    }
}

# the folder of the uvr project whose library R uses, NULL in a normal R library
.uvr.project = function() {
    lib = .libPaths()[1]
    project = dirname(dirname(lib))
    if (basename(lib)=="library" && basename(dirname(lib))==".uvr" && file.exists(file.path(project, "uvr.toml"))) project else NULL
}

# runs uvr in a project, an error if it fails
.uvr = function(project, args) {
    bin = Sys.which("uvr")
    # RStudio opened from the Dock does not know the PATH of the terminal
    if (!nzchar(bin)) bin = file.path(Sys.getenv(if (ez.getos()=="Windows") "USERPROFILE" else "HOME"), ".local/bin", if (ez.getos()=="Windows") "uvr.exe" else "uvr")
    if (!file.exists(bin)) stop("uvr manages this library, but the program uvr was not found", call.=FALSE)
    # this variable would send the packages to another library
    lib = Sys.getenv("UVR_LIBRARY", NA)
    old = setwd(project)
    on.exit({setwd(old); if (!is.na(lib)) Sys.setenv(UVR_LIBRARY=lib)})
    Sys.unsetenv("UVR_LIBRARY")
    if (system2(bin, shQuote(args))!=0) stop("uvr ", paste(args, collapse=" "), " failed, see above", call.=FALSE)
    invisible(NULL)
}

# the packages asked for in uvr.toml: name -> the text after the =
.uvr.asked = function(project) {
    lines = trimws(readLines(file.path(project, "uvr.toml"), warn=FALSE))
    header = startsWith(lines, "[")
    section = c("", lines[header])[cumsum(header)+1]
    lines = lines[grepl("dependencies]", section, fixed=TRUE) & grepl("^[^#=]+=", lines)]
    stats::setNames(trimws(sub("^[^=]+=", "", lines)), gsub("[\"' ]", "", sub("=.*", "", lines)))
}

# all packages uvr installs, with those needed by others
.uvr.locked = function(project) {
    file = file.path(project, "uvr.lock")
    lines = if (file.exists(file)) readLines(file, warn=FALSE) else character()
    gsub('^name = "|"$', "", grep('^name = "', lines, value=TRUE))
}

.uvr.not.recorded = function() message("Not installed by uvr, because it does not have these options: uvr.toml does not record this, and uvr can change it back")

#' install packages, optionally from a specific repository
#' @description Like \code{\link{install.packages}}: installs one or more packages (always,
#'   even if already installed) and passes all other arguments through. Differences:
#'   \code{dependencies} defaults to \code{TRUE}, and \code{repo} selects a repository
#'   for this call only (the previous \code{getOption("repos")} is restored afterwards).
#' @details In a library of uvr (eg, ~/uvr/rho), this is \code{uvr add}, so that uvr.toml and uvr.lock record the package:
#'   it comes from the snapshot date in uvr.toml, whatever \code{\link{ez.repo}} says, without Suggests, and one that is
#'   already there is not installed again. uvr also puts back its versions of packages that were changed without it.
#'   What uvr cannot do is still done by \code{\link{install.packages}}, with a message: \code{repo},
#'   \code{dependencies=TRUE} or \code{FALSE} if given, a file or url as \code{package}, and arguments in \code{...} other than \code{quiet}.
#' @param package character vector of one or more package names, e.g. \code{'dplyr'} or
#'   \code{c('dplyr', 'ggplot2')}
#' @param ... other arguments passed to \code{\link{install.packages}} (lib, type, ...).
#'   Note: an explicit native \code{repos=} passed here overrides \code{repo}.
#' @param dependencies passed to \code{\link{install.packages}} (default TRUE, which also
#'   installs Suggests; use NA for the native default)
#' @param repo NULL (keep current repos), 'default' (standard CRAN,
#'   \code{https://cloud.r-project.org}), 'latest' (Posit Package Manager latest,
#'   \code{https://packagemanager.posit.co/cran/latest}), or a snapshot date such as
#'   '2024-01-15' (\code{https://packagemanager.posit.co/cran/2024-01-15}). Same values as
#'   \code{\link{ez.repo}}; unlike \code{ez.repo}, it is not kept after the call.
#' @examples
#' \dontrun{
#' ez.install('dplyr')
#' ez.install("dplyr")
#' ez.install(c('dplyr', 'ggplot2'))
#' ez.install('dplyr', repo='2024-01-15')    # snapshot for this call only
#' ez.install('dplyr', repo='latest')        # latest Posit Package Manager CRAN
#' ez.install('dplyr', repo='default')       # standard CRAN
#' ez.install('dplyr', dependencies=FALSE)
#' }
#' @export
ez.install = function(package, ..., dependencies=TRUE, repo=NULL){
    project = .uvr.project()
    if (!is.null(project)) {
        args = list(...)
        if (is.null(repo) && (missing(dependencies) || is.na(dependencies[1])) && all(names(args)=="quiet") && length(names(args))==length(args) && !any(grepl("[/\\\\]|\\.(tar\\.gz|tgz|zip)$", package))) {
            return(.uvr(project, c("add", if (isTRUE(args$quiet)) "-q", package)))
        }
        .uvr.not.recorded()
    }
    if (!is.null(repo)) {
        old = options(repos = getOption("repos"))
        on.exit(options(old), add = TRUE)
        suppressMessages(capture.output(ez.repo(repo)))
    }
    install.packages(package, ..., dependencies=dependencies)
}

#' attach packages, installing any that are missing first
#' @description Like \code{\link{require}} for one or more packages, but missing packages
#'   are installed via \code{\link{ez.install}} (with its defaults) before attaching.
#' @param package character vector of one or more package names, e.g. \code{'dplyr'} or
#'   \code{c('dplyr', 'ggplot2')}
#' @param ... other arguments passed to \code{\link{require}} (quietly, warn.conflicts, ...)
#' @param lib.loc library location(s), used for both the installed check and \code{\link{require}}
#' @param repo NULL (keep current repos), 'default' (standard CRAN,
#'   \code{https://cloud.r-project.org}), 'latest' (Posit Package Manager latest,
#'   \code{https://packagemanager.posit.co/cran/latest}), or a snapshot date such as
#'   '2024-01-15'. Same values as \code{\link{ez.repo}}; applies only to the install, if one
#'   is needed, and is not kept afterwards.
#' @return invisibly, a named logical vector: was each package attached successfully
#' @examples
#' \dontrun{
#' ez.require('dplyr')
#' ez.require("dplyr")
#' ez.require(c('dplyr', 'ggplot2'))
#' ez.require('dplyr', repo='2024-01-15')    # install from snapshot if missing
#' ez.require('dplyr', repo='latest')        # install from latest Posit CRAN if missing
#' ez.require('dplyr', quietly=TRUE)         # passed to require()
#' }
#' @export
ez.require = function(package, ..., lib.loc=NULL, repo=NULL){
    missing.pkgs = package[!vapply(package, function(p) nzchar(system.file(package=p, lib.loc=lib.loc)), logical(1))]
    if (length(missing.pkgs)) ez.install(missing.pkgs, repo=repo)
    res = vapply(package, function(p) require(p, lib.loc=lib.loc, character.only=TRUE, ...), logical(1))
    invisible(res)
}

#' detach a package and unload it, the opposite of library()
#' @param package name of the package, in quotes
#' @seealso \code{\link{ez.remove}} to delete it from the computer
#' @export
ez.unload = function(package){
    search_item = paste("package", package, sep = ":")
    while(search_item %in% search()){
        detach(search_item, unload = TRUE, character.only = TRUE)
        cat(sprintf('unloaded %s\n',search_item))
    }
}

#' install a package from GitHub
#' @details In a library of uvr (eg, ~/uvr/rho), this is \code{uvr add}, or \code{uvr update} for the newest commit of a
#'   repository that is already there, so that uvr.toml and uvr.lock record it. Other forms of \code{repo}, and any argument
#'   in \code{...}, are for \code{\link[remotes]{install_github}}, with a message.
#' @param repo the repository, eg, "user/repo" or "user/repo@@ref"
#' @param ... passed to \code{\link[remotes]{install_github}}
#' @export
ez.github = function(repo, ...) {
    project = .uvr.project()
    if (!is.null(project)) {
        if (...length()==0 && all(grepl("^[^/@#:]+/[^/@#:]+(@[^*]+)?$", repo))) {
            before = .uvr.asked(project)
            .uvr(project, c("add", repo))
            # add leaves a repository that is already there at its old commit
            after = .uvr.asked(project)
            git = sub('.*git = "([^"]*)".*', "\\1", after)
            same = names(after)[git %in% sub("@.*", "", repo) & after %in% before]
            if (length(same)) .uvr(project, c("update", same))
            return(invisible(NULL))
        }
        .uvr.not.recorded()
    }
    remotes::install_github(repo, ...)
}

#' remove installed packages
#' @details In a library of uvr (eg, ~/uvr/rho), this is \code{uvr remove} and \code{uvr sync}, which also remove the packages
#'   that only these needed. A package that others still need stays, with a message. Packages that uvr did not install, and
#'   calls with arguments in \code{...}, are for \code{\link{remove.packages}}.
#' @param package character vector of one or more package names
#' @param ... passed to \code{\link{remove.packages}}
#' @export
ez.remove = function(package, ...) {
    project = .uvr.project()
    if (!is.null(project) && ...length()==0) {
        asked = intersect(package, names(.uvr.asked(project)))
        if (length(asked)) {
            .uvr(project, c("remove", asked))
            .uvr(project, "sync")
        }
        needed = intersect(package, .uvr.locked(project))
        if (length(needed)) message("Not removed, other packages need: ", paste(needed, collapse=", "))
        package = setdiff(package, c(asked, needed))
        if (length(package)==0) return(invisible(NULL))
    }
    remove.packages(package, ...)
}

#' @rdname ez.remove
#' @export
ez.uninstall = function(package, ...) ez.remove(package, ...)

#' clear the console, delete all variables and close the plot, or only some of these
#' @param area "all" three, or one or two of "console", "vars" and "plot". "vars" are all variables of the workspace, except those that start with a dot
#' @param var the names of variables: deletes only these, and area is ignored
#' @examples
#' \dontrun{
#' ez.clear()               # also deletes all variables
#' ez.clear("console")
#' ez.clear(var=c("x","y"))
#' }
#' @export
ez.clear = function(area='all', var=NULL) {
    # a variable can have the name of an area, so names are not accepted as area
    if (!is.null(var)) {rm(list=var, envir = .GlobalEnv); area = character()}
    else .choice(area, c('all','console','vars','plot'), several=TRUE)
    has = function(what) any(c('all',what) %in% area)

    if (has('console')) {
        # cat("\014")  # clear console ctrl+l
        cat(rep("\n",50)) # "visually" clear
    }
    if (has('vars')) {
        # rm(list=ls()) # clear workspace
        # rm(list = ls(all=TRUE, .GlobalEnv), envir = .GlobalEnv) # clear also .hidden objects
        rm(list = ls(.GlobalEnv), envir = .GlobalEnv)
    }
    if (has('plot')) {
        try(dev.off(), silent=TRUE)  # clear plot
        # dev.off(dev.list()["RStudioGD"])
    }
    null = gc()  # call garbage collection
}

#' find which attached package a function or variable is in, same as \code{\link{find}}
#' @param ... passed to \code{\link{find}}
#' @examples
#' ez.which("lm")    # "package:stats"
#' @export
ez.which = function(...) find(...)

#' versions of R, the system and the packages in use, same as \code{\link{sessionInfo}}
#' @param ... passed to \code{\link{sessionInfo}}
#' @note For the variables, see \code{\link{ls.str}}
#' @seealso \code{\link{ez.ver}} for all installed packages
#' @export
ez.session = function(...) sessionInfo(...)

#' list the attached packages in the order in which R searches them, like path in matlab, same as \code{\link{search}}
#' @param ... passed to \code{\link{search}}
#' @seealso \code{\link{ez.which}}, \code{\link{ez.env}} for the folder of the packages
#' @export
ez.path = function(...) search(...)

#' run a command in the shell, wrapper of \code{\link{system}}
#' @param cmd the command, one text
#' @param ... passed to \code{\link{system}}, eg, intern=TRUE to return what it prints
#' @examples
#' ez.run("echo hello")
#' @export
ez.run = function(cmd, ...) system(cmd, ...)

# the Bark key: the environment variable BARK_KEY, else what the command in the option ez.bark.command prints
.bark.key = function() {
    key = Sys.getenv("BARK_KEY")
    command = getOption("ez.bark.command")
    # R on Windows starts programs without a shell
    if (!is.null(command) && ez.getos()=="Windows") command = paste("cmd /c", command)
    if (key=="" && !is.null(command)) key = c(suppressWarnings(tryCatch(system(command, intern=TRUE, ignore.stderr=TRUE), error=function(e) "")), "")[1]
    trimws(key)
}

# keeps the key for the next sessions, the other lines of the file stay
.save.bark.key = function(key) {
    file = Sys.getenv("R_ENVIRON_USER")
    if (file=="") file = "~/.Renviron"
    old = if (file.exists(file)) readLines(file, warn=FALSE) else character()
    writeLines(c(grep("^\\s*BARK_KEY\\s*=", old, value=TRUE, invert=TRUE), paste0("BARK_KEY=", key)), file)
    # only for this user
    Sys.chmod(file, "600")
    Sys.setenv(BARK_KEY=key)
    cat("Saved in", path.expand(file), "\n")
}

# path of the program notify of the author, which encrypts the message and has its own keys. NULL if it is not there
.notify.program = function() {
    if (ez.getos()=="Windows") return(NULL)
    path = Sys.which("notify")
    # RStudio opened from the Dock does not know the PATH of the terminal
    if (!nzchar(path)) path = path.expand("~/.local/bin/notify")
    # other programs have this name too
    if (file.exists(path) && any(grepl("Bark", suppressWarnings(system2(path, "--help", stdout=TRUE, stderr=TRUE, timeout=5))))) unname(path)
}

#' send a notification to your iPhone, eg, when a long job is done
#' @details
#' If the author's program notify is installed, it sends the message, encrypted and with its own keys. Otherwise:
#'
#' It uses the free app Bark (<https://bark.day.app>), without an account. The app shows an address like
#' https://api.day.app/KEY/..., where KEY is the key of your phone.
#'
#' The first time, ez.notify (or ez.setup) asks for the key, sends the message, and saves the key as \code{BARK_KEY=KEY} in ~/.Renviron.
#' A script cannot ask, so call ez.notify once in the console before, or set the environment variable BARK_KEY.
#' If you keep the key in a password manager, set the command that prints it instead, eg, in ~/.Rprofile:
#' \code{options(ez.bark.command="pass show bark")}
#'
#' The message goes through the servers of Bark and Apple, so do not send data or names.
#' @param title text
#' @param body default NULL, more text below the title
#' @return TRUE if it was sent, invisibly. If not, there is a warning instead of an error, to not lose the job that is done
#' @examples
#' \dontrun{
#' ez.notify('Job done')
#' ez.notify('Simulation', 'Model 3 failed')
#' }
#' @export
ez.notify = function(title, body=NULL) {
    program = .notify.program()
    if (!is.null(program)) {
        got = suppressWarnings(system2(program, c("--", shQuote(enc2utf8(title)), if (!is.null(body)) "-"), input=if (!is.null(body)) enc2utf8(body), stdout=TRUE, stderr=TRUE, timeout=60))
        sent = is.null(attr(got,"status"))
        if (!sent) warning("notification not sent: ", paste(got,collapse=" "), call.=FALSE)
        return(invisible(sent))
    }
    key = .bark.key()
    ask = key=="" && interactive()
    if (ask) {
        cat("The app Bark on your iPhone shows an address like https://api.day.app/KEY/...\n")
        # the whole address is fine too
        key = sub("/.*", "", sub("^https?://[^/]*/", "", trimws(readline("Your key (Enter to skip): "))))
        if (key=="") return(invisible(FALSE))
    }
    problem = if (key=="") "no Bark key, see ?ez.notify" else tryCatch({
        # Bark needs a body, the title is optional
        json = jsonlite::toJSON(c(list(device_key=key, body=if (is.null(body)) title else body, group="R"), if (!is.null(body)) list(title=title)), auto_unbox=TRUE)
        handle = curl::new_handle(postfields=enc2utf8(as.character(json)), timeout=20)
        curl::handle_setheaders(handle, "Content-Type"="application/json; charset=utf-8")
        got = curl::curl_fetch_memory("https://api.day.app/push", handle)
        # the answer repeats a wrong key
        if (got$status_code!=200) paste("Bark answered", got$status_code, gsub(key, "KEY", rawToChar(got$content), fixed=TRUE))
    }, error=conditionMessage)
    if (!is.null(problem)) warning("notification not sent: ", problem, call.=FALSE)
    else if (ask) .save.bark.key(key)
    invisible(is.null(problem))
}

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

#' wait until the user presses Enter
#' @seealso \code{\link{ez.sleep}} to wait for some seconds
#' @export
ez.pause = function(){
    # https://diego.assencio.com/?index=86c137b502561d44b8be02f06d80ee16

    # https://support.rstudio.com/hc/en-us/articles/200713843?version=1.1.463&mode=desktop
    # https://stat.ethz.ch/R-manual/R-devel/library/base/html/options.html
    # from rstudio debug help page: Menu Debug-->On Error-->
    # set debug level, so that one can escape to cancel without invoking debug
    # options(error = utils::recover)
    # type c to return to recover from the browser. Type another frame number to browse some more, or type 0 to exit recover.
    op = options(error = NULL)
    on.exit(options(op))
    if (interactive())
    {
        invisible(readline(prompt = "Press <Enter> to continue..."))
    }
    else
    {
        cat("Press <Enter> to continue...")
        invisible(readLines(file("stdin"), 1))
    }
}
