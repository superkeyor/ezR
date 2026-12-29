# strings, regular expressions, printing

#' fill values into text, where they stand in braces, same as \code{\link[glue]{glue}}
#' @param ... passed to \code{\link[glue]{glue}}
#' @param .envir where the values in braces are looked up
#' @examples
#' n = 3
#' ez.sprintf('{n} files, {n*2} pages')
#' @export
ez.sprintf = function(..., .envir=parent.frame()) glue::glue(..., .envir=.envir)

#' turn text into valid names for variables, with _ instead of . and other characters
#' @param ... passed to \code{\link{make.names}}
#' @examples
#' ez.make.names(c("a b", "1c"))    # "a_b" "X1c"
#' @export
ez.make.names = function(...){
    r = make.names(...)
    r = gsub(pattern = "[[:space:][:punct:]]", replacement = "_", r)
    return(r)
}

#' put double quotes around each element of a vector
#' @param x a vector
#' @return a vector of text
#' @examples
#' ez.quoted(c("a","b"))
#' @seealso \code{\link{ez.vv}}, which makes one text of all elements
#' @export
ez.quoted = function(x){
    base::strsplit(paste0('"', x, '"',collapse = '/|||/'), split = '/|||/',fixed = TRUE)[[1]]
}

#' reverse the characters of text
#' @param x a string or a vector of strings
#' @examples
#' ez.strrev('abc')    # 'cba'
#' @export
ez.strrev = function(x) {
    vapply(strsplit(as.character(x), ""), function(e) if (anyNA(e)) NA_character_ else paste(rev(e), collapse = ""), "")
}

#' compare text without regard to case, spaces and punctuation
#' @param x a string or a vector of strings
#' @param y a string or a vector of strings
#' @param ignore.case ignore the difference between upper and lower case
#' @param ignore.space ignore spaces
#' @param ignore.punct ignore punctuation
#' @return TRUE or FALSE for each pair
#' @examples
#' ez.strcomp("Mini-Mental State", "mini mental state")    # TRUE
#' @export
ez.strcomp = function(x,y,ignore.case=TRUE,ignore.space=TRUE,ignore.punct=TRUE) {
    if (ignore.space) {
        x = gsub('[[:space:]]','',x,perl=TRUE)
        y = gsub('[[:space:]]','',y,perl=TRUE)
    }
    if (ignore.punct){
        x = gsub('[[:punct:]]','',x,perl=TRUE)
        y = gsub('[[:punct:]]','',y,perl=TRUE)
    }
    if (ignore.case){
        x = tolower(x)
        y = tolower(y)
    }
    return(x==y)
}

#' find what matches a regular expression, and where (case sensitive)
#' @param x one string
#' @param pattern the regular expression to look for
#' @param ignore.case ignore the difference between upper and lower case
#' @param once TRUE finds the first match only, FALSE all matches
#' @param split whether to return also the text between the matches
#' @return a list:
#' \cr $start and $end: positions of the first and last character of each match
#' \cr $match: the text of each match
#' \cr $split: the pieces of text that do not match, NULL if split=FALSE
#' \cr Without any match, all are NULL, but with split=TRUE $split is the whole string
#' @examples
#' ez.regexp("a1b22c", "[0-9]+")$match               # "1" "22"
#' ez.regexp("a1b22c", "[0-9]+", split=TRUE)$split    # "a" "b" "c"
#' @seealso \code{\link{ez.regexpi}}, \code{\link{ez.regexprep}}
#' @export
ez.regexp = function (x, pattern, ignore.case = FALSE, once = FALSE, split = FALSE) {
    stopifnot(is.character(pattern), is.character(x))
    if (length(pattern) > 1) {
        warning("Only the first string in argument 'pattern' is taken.")
        pattern = pattern[1]
    }
    if (length(x) > 1) {
        warning("Only the first string in argument 'x' is taken.")
        x = x[1]
    }
    if (is.na(pattern) || is.na(x))
        stop("In arguments 'pattern' and 'x' NA values not allowed.")
    if (once) {
        res = regexpr(pattern, x, ignore.case = ignore.case, perl = TRUE)
    }
    else {
        res = gregexpr(pattern, x, ignore.case = ignore.case, perl = TRUE)[[1]]
    }
    if (length(res) == 1 && res < 0)
        if (split)
            return(list(start = NULL, end = NULL, match = NULL,
                        split = x))
    else return(list(start = NULL, end = NULL, match = NULL,
                     split = NULL))
    rstart = res
    rend = rstart + attr(res, "match.length") - 1
    attr(rstart, "match.length") = attr(rend, "match.length") <- NULL
    rmatch = substring(x, rstart, rend)
    if (split) {
        n = nchar(x)
        rs = c(0, rstart, n + 1)
        re = c(0, rend, n + 1)
        rsplit = c()
        for (i in 1:(length(rs) - 1)) {
            if (rs[i + 1] - re[i] > 1)
                rsplit = c(rsplit, substr(x, re[i] + 1, rs[i +
                                                                1] - 1))
        }
    }
    else {
        rsplit = NULL
    }
    list(start = rstart, end = rend, match = rmatch, split = rsplit)
}

#' find what matches a regular expression, and where (case insensitive)
#' @inheritParams ez.regexp
#' @return a list, as in \code{\link{ez.regexp}}
#' @examples
#' ez.regexpi("aBAb", "a")$match    # "a" "A"
#' @seealso \code{\link{ez.regexp}}, \code{\link{ez.regexprepi}}
#' @export
ez.regexpi = function (x, pattern, ignore.case = TRUE, once = FALSE, split = FALSE) {
    # A list with components start and end as numeric vectors indicating the start and end positions of the matches.
    # match contains each exact match, and split contains the character vector of splitted strings.
    # If no match is found all components will be NULL, except split that will contain the whole string if split = TRUE.
    # $start, $end, $match, $split
    ez.regexp(x, pattern, ignore.case, once, split)
}

#' remove spaces at both ends of text, and make several spaces within it one
#' @param x a string, a vector of strings or a data frame. A space is also a tab or a line break
#' @param how 1=left only, 2=right only, 3=left and right, 4=left and right, and several spaces in the middle become one.
#' Ignored for a data frame: text and factors are always trimmed left and right only. Factors keep the order of their levels, without those that are not in the data
#' @examples
#' ez.trim("  Hi    buddy   what's up    Bro ")    # "Hi buddy what's up Bro"
#' @seealso \code{\link{trimws}}
#' @export
ez.trim = function (x, how=4){
    if (is.data.frame(x)) {
        return(.each.col(x, NULL, function(e) {
            if (!is.factor(e) && !is.character(e)) return(e)
            e = .haven.labels(e); labs = .value.labels(e)
            if (is.character(labs)) labs[] = trimws(labs)
            .put.labels(if (is.factor(e)) .trimmed.factor(trimws(e), e) else trimws(e), labs, ez.label.var(e))
        }))
    }
    # http://stackoverflow.com/a/25734388/2292993
    if (how==4) return(gsub("(?<=[\\s])\\s*|^\\s+|\\s+$", "", x, perl=TRUE))
    trimws(x, c("left","right","both")[how])
}

#' replace text as it is written, without regular expressions (case sensitive)
#' @param x a string or a vector of strings
#' @param pattern the text to look for
#' @param replacement the replacement
#' @param once TRUE replaces the first match only, FALSE all matches
#' @examples
#' ez.strreplace("a.b.c", ".", "-")                # "a-b-c"
#' ez.strreplace("a.b.c", ".", "-", once=TRUE)     # "a-b.c"
#' @seealso \code{\link{ez.regexprep}}, \code{\link{ez.regexprepi}}, \code{\link{ez.strrev}}. For values in a data frame: \code{\link{ez.recode}}, \code{\link{ez.replace}}, \code{\link{ez.replacewhen}}, \code{\link{ez.factorname}}
#' @export
ez.strreplace = function (x, pattern, replacement, once = FALSE){
    if (once) {
        sub(pattern, replacement, x, fixed = TRUE)
    }
    else {
        gsub(pattern, replacement, x, fixed = TRUE)
    }
}

#' replace what matches a regular expression (case sensitive)
#' @param x a string or a vector of strings
#' @param pattern the regular expression to look for
#' @param replacement the replacement. \\1 stands for what the first parentheses of pattern matched
#' @param ignore.case ignore the difference between upper and lower case
#' @param once TRUE replaces the first match only, FALSE all matches
#' @examples
#' ez.regexprep("a1b22c", "[0-9]+", "-")    # "a-b-c"
#' @seealso \code{\link{ez.strreplace}}, \code{\link{ez.regexprepi}}
#' @export
ez.regexprep = function (x, pattern, replacement, ignore.case = FALSE, once = FALSE){
    if (!is.character(x))
        stop("Argument 'x' must be a character vector.")
    if (!is.character(pattern) || !is.character(replacement))
        stop("Arguments 'pattern' and 'replacement' must be simple character strings.")
    if (once) {
        sub(pattern, replacement, x, ignore.case = ignore.case, perl = TRUE)
    }
    else {
        gsub(pattern, replacement, x, ignore.case = ignore.case, perl = TRUE)
    }
}

#' replace what matches a regular expression (case insensitive)
#' @inheritParams ez.regexprep
#' @examples
#' ez.regexprepi("aBAb", "a", "-")    # "-B-b"
#' @seealso \code{\link{ez.strreplace}}, \code{\link{ez.regexprep}}
#' @export
ez.regexprepi = function (x, pattern, replacement, ignore.case = TRUE, once = FALSE){
    ez.regexprep(x, pattern, replacement, ignore.case, once)
}

#' join strings with a separator, which comes first as in python, wrapper of \code{\link{paste}}
#' @param sep what to put between the strings, nothing by default
#' @param ... strings or vectors to join. Vectors are joined element by element
#' @examples
#' ez.join('','a',' x ','b')     # "a x b"
#' ez.join('_',c('a','b'),1:2)    # "a_1" "b_2"
#' @export
ez.join = function(sep='',...){
    paste(...,sep=sep)
}

#' print a vector in one line without quotes and [1], and optionally write it to a file, wrapper of \code{\link{cat}}
#' @param x a vector. A factor is printed as its codes: ez.print(factor(4:5)) gives 1 2
#' @param path a file to write to as well. ''=none
#' @param append TRUE adds to the end of the file, FALSE overwrites it
#' @param sep what to put between the elements in the file, nothing by default. On the screen it is always a space
#' @param fill for the file: FALSE starts a new line only at "\\n", TRUE also at the width of the screen, a number at this width
#' @param labels text at the start of the lines in the file. Ignored if fill is FALSE
#' @return nothing. Each call prints one line
#' @examples
#' ez.print(c('p','=',.05))    # p = 0.05
#' \dontrun{
#' ez.print('done', 'output.txt')
#' }
#' @seealso \code{\link{ez.pprint}}, \code{\link{ez.logon}}, \code{\link{sprintf}}, \code{\link{ez.join}}
#' @export
# above \\ used, because of Rd compilation, not because the actual syntax
ez.print = function(x, path = '', append = TRUE, sep='', fill = FALSE, labels = NULL){
    if (path!='') cat(x, "\n", file=path, sep=sep, fill=fill, labels=labels, append=append)
    cat(x, "\n")
}

#' print text in color
#' @param text what to print
#' @param color a color or style of crayon: black, red, green, yellow, blue, magenta, cyan, white, silver, bgWhite, bgGreen, bgCyan, bold, italic, underline, strikethrough etc
#' @examples
#' ez.pprint('careful', 'red')
#' @seealso \code{\link{ez.print}}
#' @export
ez.pprint = function(text,color='green') {
    paint = getExportedValue("crayon", color)
    cat(paint(paste0(text, "\n")), sep="")
}
