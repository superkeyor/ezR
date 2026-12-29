# set up this computer for ezR: packages of uvr's R, RStudio, fonts, notifications

# puts the lines of inst/uvr-site.R into the startup file of an R, in place of the ones of an earlier version
.setup.site = function(file) {
    block = readLines(system.file("uvr-site.R", package="ezR"))
    old = if (file.exists(file)) readLines(file) else character()
    a = match(block[1], old)
    b = match(block[length(block)], old)
    rest = if (is.na(a) || is.na(b)) old else old[-(a:b)]
    new = c(rest, block)
    if (!identical(new, old)) writeLines(new, file)
    invisible(!identical(new, old))
}

# the same setting as Tools > Global Options > General > R version; the other settings in RStudio's config.json stay
.setup.rstudio = function(file, r, os=ez.getos()) {
    old = if (file.exists(file) && file.size(file)>0) jsonlite::fromJSON(file, simplifyVector=FALSE) else list()
    key = c(Darwin="macos", Windows="windows", Linux="linux")[[os]]
    new = old
    new$platform[[key]]$rExecutablePath = r
    # RStudio ignores a choice that was made when this variable had another value
    new$platform[[key]]$rstudioWhichRWhenChosen = Sys.getenv("RSTUDIO_WHICH_R")
    # these two come before the choice
    if (os=="Windows") new$platform[[key]][c("useDefault32BitR","useDefault64BitR")] = list(FALSE, FALSE)
    if (identical(new, old)) return(invisible(FALSE))
    dir.create(dirname(file), recursive=TRUE, showWarnings=FALSE)
    writeLines(jsonlite::toJSON(new, auto_unbox=TRUE, pretty=TRUE, null="null", digits=NA), file, useBytes=TRUE)
    invisible(TRUE)
}

#' set up fonts, RStudio and notifications for ezR, once per computer
#' @details
#' With the R of uvr (installed by ezR's install.sh or install.ps1, which run this function at the end):
#'
#' 1) R finds the packages of ~/uvr/rho, or of the uvr project in the current folder. This is written to the startup file of
#' that R (Rprofile.site), not to your own .Rprofile.
#'
#' 2) RStudio uses this R, as if chosen in Tools > Global Options > General > R version, where you can change it.
#'
#' With any R: the fonts of this computer are imported for plots, which takes about a minute, unless this was done before.
#'
#' In the console, it also asks for the key of the app Bark, for \code{\link{ez.notify}}, unless there is one. Press Enter to
#' skip this. The installers cannot ask.
#' @return nothing
#' @note after installing a new font, import again with \code{extrafont::font_import(prompt=FALSE)}
#' @examples
#' \dontrun{
#' ez.setup()
#' }
#' @export
ez.setup = function(){
    if (grepl("/.uvr/r-versions/", gsub("\\", "/", R.home(), fixed=TRUE), fixed=TRUE)) {
        .setup.site(file.path(R.home("etc"), "Rprofile.site"))
        os = ez.getos()
        # RStudio may be installed later: it reads the file when it starts. Linux often has no screen, so there it must exist
        if (os!="Linux" || nzchar(Sys.which("rstudio"))) {
            folder = switch(os, Darwin="~/Library/Application Support/RStudio", Windows=file.path(Sys.getenv("APPDATA"), "RStudio"), Linux="~/.config/RStudio")
            # RStudio itself changes R.exe to Rterm.exe
            r = normalizePath(file.path(R.home("bin"), if (os=="Windows") "Rterm.exe" else "R"))
            if (.setup.rstudio(file.path(folder, "config.json"), r)) cat("RStudio uses", r, "from its next start\n")
        }
    }

    n = length(suppressMessages(extrafont::fonts()))
    if (n==0) {
        cat("Importing the fonts of this computer, about a minute (messages about a single font do not matter) ...\n")
        # it reports every font, and every one it cannot read
        utils::capture.output(suppressWarnings(suppressMessages(extrafont::font_import(prompt=FALSE))))
        n = length(suppressMessages(extrafont::fonts()))
    }
    cat(n, "fonts for plots\n")

    if (interactive() && is.null(.notify.program()) && .bark.key()=="") {
        cat("Optional: notifications on your iPhone with ez.notify()\n")
        ez.notify("ezR", "Notifications from R work")
    }
    return(invisible(NULL))
}
