# environment, packages, repositories, system, mail

#' alias of \code{\link{stop}}
#' @param ... passed to \code{\link{stop}}
#' @param call. whether the call is part of the error message
#' @export
ez.error = function(..., call.=FALSE) stop(..., call.=call.)

#' retry, wrapper of \code{\link{try}}
#' @param expr no need to quote the expr
#' @param times max number of retry attempts
#' @param pause time in seconds between attempts
#' @param print2scr print each failed attempt
#' @param is.error a function that tells whether the result is an error
#' @note see also \code{\link[purrr]{insistently}}
#' retry(func_that_might_fail(param1, param2), times=10, pause=2) to retry calling that function
#' with those parameters, give up after 10 errors, and pause 2 seconds between attempts.
#' @export
ez.retry = function(expr, times=5, pause=3, print2scr=FALSE, is.error=function(x) "try-error" %in% class(x)) {
    # https://stackoverflow.com/a/26973761/2292993
    attempts = 0
    retval = try(eval(expr))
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
        # Warning in eval(expr) : restarting interrupted promise evaluation
        retval = suppressWarnings(try(eval(expr)))
    }
    return(retval)
}

#' exit without prompt to save workspace image
#' @export
exit = function() { q("no") }

#' debug mode on/off 1/0 T/F. NULL-> getOption('debug')
#' @param mode 1/TRUE=on, 0/FALSE=off, NULL=return the current mode
#' @return if mode=NULL, returns invisible T/F (unset=T in an interactive session). if mode=1/0, returns nothings
#' @export
ez.debug = function(mode=NULL) {
    if (is.null(mode)) {
        opt = getOption('debug')
        if (is.null(opt)) {ez.pprint(sprintf('Debug Mode Status: Unset, As %s', if (interactive()) 'ON' else 'OFF')); opt=interactive()}
        else if (opt==TRUE) ez.pprint('Debug Mode Status: ON')
        else if (opt==FALSE) ez.pprint('Debug Mode Status: OFF')
        return(invisible(opt))
    }
    else if (mode==1) {options(debug=TRUE); ez.pprint('Set Debug Mode to ON')}
    else if (mode==0) {options(debug=FALSE); ez.pprint('Set Debug Mode to OFF')}
    return(invisible(NULL))
}

#' get/set warn error mode
#' @param mode 1/0/NULL. if 1/0, set mode; if NULL, get mode, wrapper of getOption('warn')
#' @param print2scr print what is done
#' @return invisible 1/0/NULL (corresponding to old--if set, or current--if get, status on/off/Not set)
#' @export
ez.warn = function(mode=NULL,print2scr=TRUE) {
    opt = getOption('warn')

    if (is.null(mode)) {
        if (is.null(opt) & print2scr) ez.pprint('Warn Error Mode Status: Not set yet')
        else if (opt==2 & print2scr) ez.pprint('Warn Error Mode Status: On')
        else if (opt<2 & print2scr) ez.pprint('Warn Error Mode Status: Off')
    }
    else if (mode==1) {
        options(warn=2)
        if (print2scr) ez.pprint('Warn Error Mode Status: On')}
    else if (mode==0) {
        options(warn=1)
        if (print2scr) ez.pprint('Warn Error Mode Status: Off')}

    if (is.null(opt)) return(invisible(NULL))
    else return(invisible(opt-1))
}

#' print out or set the repo
#' @param repo NULL=print out current repo; 'default'='https://cloud.r-project.org' (standard CRAN); 'latest'='https://packagemanager.posit.co/cran/latest'; else like '2016-08-01'='https://packagemanager.posit.co/cran/2016-08-01'
#' \cr 'pinned'=the dated snapshot this version of ezR was tested with
#' @return NULL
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
#' @param pkg package name, e.g. "XML"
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
#' ez.find.bin("XML")
#' ez.find.bin("XML", version="3.99-0.16", install=TRUE)
#' ez.find.bin("XML", refine=FALSE)
#' }
#' @export
ez.find.bin = function(pkg, start="2023-12-21", end=Sys.Date(), by="1 month",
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

        has = !is.null(ap) && pkg %in% rownames(ap)
        ver = if (has) unname(ap[pkg,"Version"]) else NA_character_
        found = has && (is.null(version) || ver==version)

        if (print2scr){
            msg = if (found) paste('FOUND', pkg, ver)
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

        cmd = sprintf('install.packages("%s", repos = "%s", type = "binary")', pkg, r$repo)
        res = list(package=pkg, version=r$version, date=format(hi), repo=r$repo, cmd=cmd,
                   scan_date=d, platform=.Platform$pkgType, rversion=rver)
        if (print2scr) cat('first date with binary:', res$date, pkg, res$version, '\n')
        # always print the command to install this binary
        cat(cmd, '\n')
        if (install) utils::install.packages(pkg, repos=r$repo, type="binary")
        return(invisible(res))
    }

    message('no binary of ', pkg, if (!is.null(version)) paste0(' ', version), ' found for R ', rver,
            ' on ', .Platform$pkgType, ' between ', format(start), ' and ', format(end))
    return(invisible(NULL))
}

#' print env
#' @return invisible NULL
#' @export
ez.env=function(){
    message('\n',"Using library: ", .libPaths()[1])
    return(invisible(NULL))
}

# #' switch env
# #' @description switch env
# #' @param env NULL=print out current env (.libPaths()[1]); use symlink to trick (see code)
# #' @return returns NULL
# #' @export
# ez.env=function(env=NULL){
#     if (is.null(env)) {
#         cat(readChar('~/Dropbox/Apps/RStudio/R3.3_library/note.txt', 1e5))
#         message('\n',"Using library: ", .libPaths()[1])
#         return(invisible(NULL))
#     }

#     # if existing library is a symlink
#     if (Sys.readlink('/Library/Frameworks/R.framework/Versions/3.3/Resources/library') != '') {
#         file.remove('/Library/Frameworks/R.framework/Versions/3.3/Resources/library')
#     }

#     file.symlink(sprintf('~/Dropbox/Apps/RStudio/R3.3_library/%s/', env),
#         '/Library/Frameworks/R.framework/Versions/3.3/Resources/library')

#     # restart r session (restart does not reset .libPaths, so do not use)
#     # https://stackoverflow.com/questions/6313079/quit-and-restart-a-clean-r-session-from-within-r
#     # .rs.restartR()
#     message('Please restart RStudio to make the change take effect!')
#     system('killall RStudio; open -a RStudio')
#     return(invisible(NULL))
# }

#' @rdname ez.env
#' @export
ez.envr = ez.env

#' sedit
#' @param file path of the file, the current script by default
#' @export
sedit = function(file=ez.csf()) .sublime(file)

#' profile
#' @export
profile = function(){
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
        ez.execute(paste(c('"C:\\Program Files\\Sublime Text 3\\subl.exe"', sprintf('"%s"',files)), collapse=' '), wait=FALSE)
    } else {
        ez.execute(paste(c("open -a 'Sublime Text'", shQuote(files)), collapse=' '))
    }
    return(invisible(NULL))
}

#' rprofile
#' @export
rprofile = function() .sublime("~/.Rprofile")

#' wrapper of \code{\link{eval}}
#' @param code R code in text, e.g., constructed with sprintf()
#' @param env caller's envir, could be environment(), .GlobalEnv (same as globalenv()), default is parent.frame()
#'        if default parent.frame() does not work properly, try passing environment()
#'        tricky/hard to hard-code/default it in this wrapper function, R does not support call stack well.
#' @return this function evaluates the code in the caller's envir, so the actual return depends on the caller/code
#' @examples
#' ez.eval('z=9',environment())
#' @export
ez.eval = function(code,env = parent.frame()){
    eval(parse(text = code),envir = env)
}

#' @rdname ez.eval
#' @export
ez.evaluate = ez.eval

#' eval sprintf
#' @param code code as a string, values in braces are filled in by \code{\link{ez.sprintf}}
#' @param env where the code is evaluated
#' @export
ez.esp = function(code,env = parent.frame()){
    code = glue::glue(code,.envir=env)
    eval(parse(text = code),envir = env)
}

#' update ez package itself
#' @param force install from github even if the local source exists
#' @export
ez.updateself = function(force=FALSE) {
    # file.exists works for folder as well
    if (ez.getos()=='Darwin' & file.exists('~/Dropbox/Apps/RStudio/ezR') & !force) {
        # system('R --vanilla CMD INSTALL --no-multiarch --with-keep.source ~/Dropbox/Apps/RStudio/ezR')
        # system('R --vanilla CMD INSTALL --no-multiarch --with-keep.source ~/Dropbox/Apps/RStudio/bzR')
        # system('R --vanilla CMD INSTALL --no-multiarch --with-keep.source ~/Dropbox/Apps/RStudio/mzR')
        system('bash ~/Dropbox/Apps/RStudio/ezR/publish.sh')
        # system('bash ~/Dropbox/Apps/RStudio/bzR/publish.sh')
        # system('bash ~/Dropbox/Apps/RStudio/mzR/publish.sh')
        cat('Please restart RStudio to make the change take effect!\n')
        cat('Enter will restore env. #+shift+Q simply restart.\n')
        ez.pause()
        savehistory(".Rhistory") # since to kill RStudio soon. save by hand, will be auto restored by RStudio
        try(fzR::fz.reload(),silent=TRUE)
        assign('pththismoment', getwd(), envir=.GlobalEnv)
        save.image('~/Downloads/tmp.rda')
        system('killall RStudio && sleep 2 && open -a RStudio', wait=FALSE)
        # system('osascript -e \'tell application "RStudio" to quit\'; open -a RStudio', wait=FALSE)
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

#' print the version of a package
#' @param pkg package name in quotes, default is NULL
#' @param all logical.  If \code{TRUE} all of the functions from the package
#' will be displayed regardless of whether they're exported or not.
#' @param character.only logical. If \code{TRUE} the input is a variable
#' containing the package name.
#' @return if pkg not provided, prints R version, installed packages/versions and etc
#' @export
ez.ver = function(pkg=NULL, all = FALSE, character.only = FALSE){
    if (!is.null(pkg)) {
        # https://github.com/trinker/pacman/blob/master/R/p_functions.R
        ns = loadNamespace(pkg)
        functions = if (all) ls(ns) else getNamespaceExports(ns)
        datas = suppressWarnings(utils::data(package = pkg)[["results"]][, 3])
        print(sort(setdiff(functions, datas)))
        cat(sprintf("%s\n%s: %s", R.version.string, pkg, as.character(packageVersion(pkg))))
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

#' @rdname ez.ver
#' @export
ez.verr = ez.ver

#' alias of \code{\link{library}}
#' @param ... passed to \code{\link{library}}
#' @export
ez.import = function(...) library(...)

#' @rdname ez.import
#' @export
ez.include = ez.import

#' install packages, optionally from a specific repository
#' @description Like \code{\link{install.packages}}: installs one or more packages (always,
#'   even if already installed) and passes all other arguments through. Differences:
#'   \code{dependencies} defaults to \code{TRUE}, and \code{repo} selects a repository
#'   for this call only (the previous \code{getOption("repos")} is restored afterwards).
#' @param pkg character vector of one or more package names, e.g. \code{'dplyr'} or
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
ez.install = function(pkg, ..., dependencies=TRUE, repo=NULL){
    if (!is.null(repo)) {
        old = options(repos = getOption("repos"))
        on.exit(options(old), add = TRUE)
        suppressMessages(capture.output(ez.repo(repo)))
    }
    install.packages(pkg, ..., dependencies=dependencies)
}

#' attach packages, installing any that are missing first
#' @description Like \code{\link{require}} for one or more packages, but missing packages
#'   are installed via \code{\link{ez.install}} (so \code{dependencies=TRUE}) before attaching.
#' @param pkg character vector of one or more package names, e.g. \code{'dplyr'} or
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
ez.require = function(pkg, ..., lib.loc=NULL, repo=NULL){
    missing.pkgs = pkg[!vapply(pkg, function(p) nzchar(system.file(package=p, lib.loc=lib.loc)), logical(1))]
    if (length(missing.pkgs)) ez.install(missing.pkgs, repo=repo)
    res = vapply(pkg, function(p) require(p, lib.loc=lib.loc, character.only=TRUE, ...), logical(1))
    invisible(res)
}

#' unload a package, wrapper of detach(pkg, unload=TRUE, character.only = TRUE)
#' @param pkg pkg name in string
#' @export
ez.unload = function(pkg){
    search_item = paste("package", pkg, sep = ":")
    while(search_item %in% search()){
        detach(search_item, unload = TRUE, character.only = TRUE)
        cat(sprintf('unloaded %s\n',search_item))
    }
}

#' alias of \code{\link[remotes]{install_github}}
#' @param repo the repository, eg, "user/repo"
#' @param ... passed to \code{\link[remotes]{install_github}}
#' @export
ez.github = function(repo, ...) remotes::install_github(repo, ...)

#' alias of \code{\link{remove.packages}}
#' @param ... passed to \code{\link{remove.packages}}
#' @export
ez.remove = function(...) remove.packages(...)

#' alias of \code{\link{remove.packages}}
#' @param ... passed to \code{\link{remove.packages}}
#' @export
ez.uninstall = function(...) remove.packages(...)

#' clear, clean  console, workspace, plot or variable(s)
#' @param area 0 all, \cr
#'             1 console only \cr
#'             2 workspace only \cr
#'             3 plot only \cr
#'             'var' particular var \cr
#'             c('var1','var2') particular vars
#' @export
ez.clear = function(area=0) {
    # area[1] used, to work around when c('var1','var2') provided
    if (area[1] == 0) {console = TRUE; workspace = TRUE; plot = TRUE}
    else if (area[1] == 1) {console = TRUE; workspace = FALSE; plot = FALSE}
    else if (area[1] == 2) {console = FALSE; workspace = TRUE; plot = FALSE}
    else if (area[1] == 3) {console = FALSE; workspace = FALSE; plot = TRUE}
    else {rm(list=area, envir = .GlobalEnv); console = FALSE; workspace = FALSE; plot = FALSE}

    if (console) {
        # cat("\014")  # clear console ctrl+l
        cat(rep("\n",50)) # "visually" clear
    }
    if (workspace) {
        # rm(list=ls()) # clear workspace
        # rm(list = ls(all=TRUE, .GlobalEnv), envir = .GlobalEnv) # clear also .hidden objects
        rm(list = ls(.GlobalEnv), envir = .GlobalEnv)
    }
    if (plot) {
        try(dev.off(), silent=TRUE)  # clear plot
        # dev.off(dev.list()["RStudioGD"])
    }
    null = gc()  # call garbage collection
}

#' @rdname ez.clear
#' @export
ez.clean = ez.clear

#' @rdname ez.clear
#' @export
ez.cl = ez.clear

#' alias of \code{\link{find}}
#' @param ... passed to \code{\link{find}}
#' @export
ez.which = function(...) find(...)

#' alias of \code{\link{sessionInfo}}
#' @param ... passed to \code{\link{sessionInfo}}
#' @return Print version information about R, the OS and attached or loaded packages.
#' @seealso \code{\link{objects}}
#' @export
ez.whos = function(...) sessionInfo(...)

#' @rdname ez.whos
#' @export
ez.who = ez.whos

#' user path like in Matlab
#' @description alias of \code{\link{search}}
#' @param ... passed to \code{\link{search}}
#' @export
ez.path = function(...) search(...)

#' alias of \code{\link{system}}
#' @param ... passed to \code{\link{system}}
#' @export
ez.execute = function(...) system(...)

#' send mail with Gmail
#' @param to email address, if multiple seperated by comma
#' @param subject 'Gmail from R'
#' @param htmlbody '<b>Gmailr</b> is a <i>very</i> handy package!' or 'Email using R.'
#' @param attachment default NULL, 'BazaarQueriesforURLData.txt'
#' @return nothing
#' @note
#' updated gmailr requires rlang >= 0.4.0, which would mess up dplyr
#' As of rlang 0.4.0, dplyr must be at least version 0.8.0.
#' dplyr 0.7.4 is too old for rlang 0.4.2.
#'
#' 1) first-time use:
#' https://github.com/r-lib/gmailr#setup
#' https://github.com/r-lib/gmailr/issues/143
#'
#' 2) Tell gmailr where the JSON lives
#' Call gmailr::gm_auth_configure(path = "path/to/downloaded/json")
#' call gmailr::gm_auth() to start the OAuth flow to verify to google
#' that you would like your gmailr project to have access to your email.
#' You will get a scary warning about an untrusted application,
#' this is because the application is the one you just created,
#' click advanced and Go to gmailr to proceed to do the oauth flow.
#' @export
ez.gmail = function(to,subject,htmlbody,attachment=NULL) {
    folder = if (ez.getos()=='Windows') ez.fp('%WINAPPS%/RStudio/gmailr') else '~/Dropbox/Apps/RStudio/gmailr'
    gmailr::gm_auth_configure(path=file.path(folder,'gmailr_credentials.json'))
    gmailr::gm_auth(email = TRUE, cache = folder)
    # https://cran.r-project.org/web/packages/gmailr/vignettes/sending_messages.html
    msg = gmailr::gm_mime()
    msg = gmailr::gm_to(msg, to)
    msg = gmailr::gm_from(msg, "Memory Lab <fmrimemorylab@gmail.com>")
    msg = gmailr::gm_subject(msg, subject)
    msg = gmailr::gm_html_body(msg, htmlbody)
    if (!is.null(attachment)) {msg = gmailr::gm_attach_file(msg, attachment)}
    gmailr::gm_send_message(msg)
    cat('Mail sent!', "\n")
}

#' detect os
#' @return 'Darwin','Linux', 'Windows', test with ==
#' @export
ez.getos = function(){
    # https://stackoverflow.com/a/40212214/2292993
    # consistent with python: Darwin, Linux, Windows
    Sys.info()[['sysname']]
}

#' pause the execution of an R script until a user presses the Enter key, no parameter () needed
#' @seealso \code{\link{ez.sleep}}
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
