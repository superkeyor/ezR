# the guide and search for users and AI agents

#' how to use ezR for an analysis, and search for functions
#' @description prints the guide without pattern, the full help of a function with its name, otherwise a list of all functions with the pattern in their name or description
#' @param topic NULL, the name of a function, or a regular expression (case insensitive)
#' @return the names of the functions found, or the path of the guide (invisible)
#' @examples
#' ez.guide()
#' ez.guide('outlier')
#' ez.guide('ez.lms')
#' @export
ez.guide = function(topic=NULL) {
    path = getNamespaceInfo('ezR','path')
    if (is.null(topic)) {
        file = file.path(path,'guide.md')
        cat(readLines(file,encoding='UTF-8',warn=FALSE), sep='\n')
        return(invisible(file))
    }
    pages = tools::Rd_db(basename(path), lib.loc=dirname(path))
    section = function(page, tag) vapply(page[vapply(page,attr,'','Rd_tag')==tag], function(s) trimws(gsub('\\s+',' ',paste(unlist(s),collapse=''))), '')
    names = lapply(pages, section, '\\alias')
    exact = vapply(names, function(n) topic %in% n, NA)
    if (any(exact)) {
        tools::Rd2txt(pages[[which(exact)[1]]], options=list(underline_titles=FALSE))
        return(invisible(topic))
    }
    text = vapply(pages, function(p) paste(c(section(p,'\\alias'),section(p,'\\title'),section(p,'\\description')),collapse=' '), '')
    found = grepl(topic, text, ignore.case=TRUE)
    if (!any(found)) cat(sprintf('no function with: %s\n', topic))
    for (i in which(found)) cat(sprintf('%s: %s\n', toString(names[[i]]), section(pages[[i]],'\\title')))
    invisible(unlist(names[found],use.names=FALSE))
}

#' how to write a cmd, the text that names the variables of a plot or test
#' @name ez.cmd
#' @description \code{"y ~ x + covariates | groups, groups / person"}. Each function takes a part of it. This is only a help page, not a function.
#' @details
#' \strong{The signs}
#' \tabular{lll}{
#' \strong{sign} \tab \strong{meaning} \tab \strong{example} \cr
#' \code{~}     \tab y by x                     \tab \code{"mpg~cyl"} \cr
#' \code{+}     \tab a covariate                \tab \code{"mpg~cyl+wt"}, \code{"mpg~cyl+wt+hp"} \cr
#' \code{|}     \tab groups                     \tab \code{"mpg~cyl|am"} \cr
#' \code{,}     \tab second groups              \tab \code{"mpg~cyl|am,gear"} \cr
#' \code{/}     \tab person, or what a line connects \tab \code{"extra~group/ID"}, \code{"score~time|sex/ID"} \cr
#' \code{|| ||| ||||} \tab other ways to show the groups, see below \tab \code{"mpg~wt||am"} \cr
#' space        \tab ignored                    \tab \code{"mpg ~ cyl | am, gear"}
#' }
#' Counts and distributions have no y and start with x: \code{"cyl|am"}.
#'
#' \strong{The forms of each function}, where z and a are groups, and g is the person (in forms with +, a and b are covariates)
#' \preformatted{
#' ez.barplot       y~x  y~x|z  y~x|z,a  y~x+a+b
#' ez.lineplot      y~x  y~x|z  y~x|z,a
#' ez.violinplot    y  y~x  y~x|z  y~x|z,a
#' ez.xyplot        y~x/g  y~x|z/g  y~x|z,a/g
#' ez.hist          x  x|z  x|z,a
#' ez.countplot     x  x|z  x|z,a  c("x1","x2","x3")
#' ez.piechart      x
#' ez.scatterplot   y~x  y~x+a+b  y~x|z  y~x+a+b|z  y~x||z  y~x+a+b||z  y~x|||z  y~x+a+b|||z  y~x||||z  y~x+a+b||||z
#' ez.scatterplot2  y~x  y~x+a+b  y~x|z  y~x+a+b|z  y~x||z  y~x+a+b||z  y~x|||z  y~x+a+b|||z
#' ez.anovas1b      y~x  y~x+a+b
#' ez.lms           y~x  y~x+a+b  y~x|z  y~x+a+b|z  y~x||z  y~x+a+b||z  y~x|||z  y~x+a+b|||z
#' ez.logistics     y~x  y~x+a+b
#' ez.fishers       y~x
#' }
#'
#' \strong{How a scatter plot shows the groups}
#' \tabular{ll}{
#' \code{"y~x|z"}    \tab colors, and one regression line for all \cr
#' \code{"y~x||z"}   \tab colors, and a regression line for each group (\code{\link{ez.scatterplot}}: in addition to the one for all) \cr
#' \code{"y~x|||z"}  \tab a panel for each group (\code{\link{ez.scatterplot2}}: a list with a plot for each) \cr
#' \code{"y~x||||z"} \tab a panel for all, and one for each group
#' }
#' In \code{\link{ez.lms}} they all mean the same: a regression for all, and one for each group.
#'
#' \strong{Continuous or discrete}
#' \tabular{lll}{
#' \strong{functions} \tab \strong{y} \tab \strong{x} \cr
#' ez.barplot, ez.lineplot, ez.violinplot, ez.anovas1b \tab continuous \tab discrete \cr
#' ez.xyplot                                \tab either      \tab discrete \cr
#' ez.scatterplot, ez.scatterplot2, ez.lms  \tab continuous  \tab continuous \cr
#' ez.logistics                             \tab two values  \tab either \cr
#' ez.fishers                               \tab discrete    \tab discrete \cr
#' ez.hist                                  \tab             \tab continuous \cr
#' ez.countplot, ez.piechart                \tab             \tab discrete
#' }
#' Groups are always discrete, covariates can be either. Discrete columns can be numbers, eg, 4, 6, 8.
#' @examples
#' ez.barplot(mtcars, "mpg~cyl|am")
#' ez.barplot(mtcars, "mpg~cyl+wt")
#' ez.xyplot(sleep, "extra~group/ID")
#' ez.scatterplot(mtcars, "mpg~wt||am", model="lm")
#' ez.countplot(mtcars, "cyl|am", position="stack")
#' r = ez.lms(mtcars, "mpg~wt+hp|am", model="lm")
#' @seealso \code{\link{ez.colsel}} for the ways to name several columns, \code{\link{ez.guide}}
NULL
