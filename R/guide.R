# the guide and search for users and AI agents

#' how to use ezR for an analysis, and search for functions
#' @description prints the guide without pattern, the full help of a function with its name, otherwise a list of all functions with the pattern in their name or description
#' @param pattern NULL, the name of a function, or a regular expression (case insensitive)
#' @return the names of the functions found, or the path of the guide (invisible)
#' @examples
#' ez.guide()
#' ez.guide('outlier')
#' ez.guide('ez.lms')
#' @export
ez.guide = function(pattern=NULL) {
    path = getNamespaceInfo('ezR','path')
    if (is.null(pattern)) {
        file = file.path(path,'guide.md')
        cat(readLines(file,encoding='UTF-8',warn=FALSE), sep='\n')
        return(invisible(file))
    }
    pages = tools::Rd_db(basename(path), lib.loc=dirname(path))
    section = function(page, tag) vapply(page[vapply(page,attr,'','Rd_tag')==tag], function(s) trimws(gsub('\\s+',' ',paste(unlist(s),collapse=''))), '')
    names = lapply(pages, section, '\\alias')
    exact = vapply(names, function(n) pattern %in% n, NA)
    if (any(exact)) {
        tools::Rd2txt(pages[[which(exact)[1]]], options=list(underline_titles=FALSE))
        return(invisible(pattern))
    }
    text = vapply(pages, function(p) paste(c(section(p,'\\alias'),section(p,'\\title'),section(p,'\\description')),collapse=' '), '')
    found = grepl(pattern, text, ignore.case=TRUE)
    if (!any(found)) cat(sprintf('no function with: %s\n', pattern))
    for (i in which(found)) cat(sprintf('%s: %s\n', toString(names[[i]]), section(pages[[i]],'\\title')))
    invisible(unlist(names[found],use.names=FALSE))
}
