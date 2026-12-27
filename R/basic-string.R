# strings, regular expressions, printing

#' alias of \code{\link[glue]{glue}}
#' @param ... passed to \code{\link[glue]{glue}}
#' @param .envir where the values in braces are looked up
#' @export
ez.sprintf = function(..., .envir=parent.frame()) glue::glue(..., .envir=.envir)

#' make.names, but replace . with _
#' @param ... passed to \code{\link{make.names}}
#' @export
ez.make.names = function(...){
    r = make.names(...)
    r = gsub(pattern = "[[:space:][:punct:]]", replacement = "_", r)
    return(r)
}

#' wrap each element of a vector around ""
#' @param x a vector
#' @return a vector
#' @export
ez.quoted = function(x){
    base::strsplit(paste0('"', x, '"',collapse = '/|||/'), split = '/|||/',fixed = TRUE)[[1]]
}

#' rev a str: 'abc'->'cba'
#' @param x a string or a vector of strings
#' @export
ez.strrev = function(x) {
    vapply(strsplit(as.character(x), ""), function(e) if (anyNA(e)) NA_character_ else paste(rev(e), collapse = ""), "")
}

#' compare if s1 exact the same as s2, but ignore case, space, punctuation
#' @param x string, supports vectorization
#' @param y string, supports vectorization
#' @param ignore.case ignore case
#' @param ignore.space ignore space
#' @param ignore.punct ignore punctuation
#' @return logic
#' @note internally strip the space, punct, and convert case, then use "==" to compare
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

#' find with regular expression (case sensitive)
#' @param x string
#' @param pattern regular expression pattern
#' @param ignore.case ignore the difference between upper and lower case
#' @param once match once or many times
#' @param split split or not (see below)
#' @return a list ($start, $end, $match, $split)
#' \cr $start and $end as numeric vectors indicating the start and end positions of the matches.
#' \cr $match contains each exact match
#' \cr $split contains the character vector of splitted strings (split by the matched pattern, ie, the rest that do not match).
#' \cr If no match is found and split=FALSE, all components will be NULL
#' \cr If no match is found and split=TRUE, all components will be NULL except that split will contain the whole string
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

#' find with regular expression (case insensitive)
#' @inheritParams ez.regexp
#' @return a list ($start, $end, $match, $split)
#' \cr $start and $end as numeric vectors indicating the start and end positions of the matches.
#' \cr $match contains each exact match
#' \cr $split contains the character vector of splitted strings (split by the matched pattern, ie, the rest that do not match).
#' \cr If no match is found and split=FALSE, all components will be NULL
#' \cr If no match is found and split=TRUE, all components will be NULL except that split will contain the whole string
#' @export
ez.regexpi = function (x, pattern, ignore.case = TRUE, once = FALSE, split = FALSE) {
    # A list with components start and end as numeric vectors indicating the start and end positions of the matches.
    # match contains each exact match, and split contains the character vector of splitted strings.
    # If no match is found all components will be NULL, except split that will contain the whole string if split = TRUE.
    # $start, $end, $match, $split
    ez.regexp(x, pattern, ignore.case, once, split)
}

#' merge multiple spaces to single space in the middle, and remove trailing/leading spaces
#' @description underlying function is \code{\link{gsub}} with regular expression
#' @param x a string or a data frame. if data frame, how will be ignored/forced to be 'both'
#' @param how a num 1=left only; 2=right only; 3=left and right; 4 (default)=left and right and merge middle
#' @examples
#' # "Hi        buddy        what's up    Bro"  --> "Hi buddy what's up bro"
#' # For portability, whitespace is taken as the character class [ \\t\\r\\n] (space, horizontal tab, line feed, carriage return).
#' @seealso \code{\link{trimws}}
#' @export
ez.trim = function (x, how=4){
    if (is.data.frame(x)) {
        return(.each.col(x, NULL, function(x) if (is.factor(x)) factor(trimws(x)) else if (is.character(x)) trimws(x) else x))
    }
    # http://stackoverflow.com/a/25734388/2292993
    if (how==4) return(gsub("(?<=[\\s])\\s*|^\\s+|\\s+$", "", x, perl=TRUE))
    trimws(x, c("left","right","both")[how])
}

#' replace string or string vectors literally
#' @description support single string, vectors
#' \cr case sensitive! wrapper of sub, gsub
#' @param x a string or a vector of strings
#' @param pattern what to look for
#' @param replacement the replacement
#' @param once TRUE replaces the first match only, FALSE all matches
#' @seealso \code{\link{ez.recode}}, \code{\link{ez.recode2}}, \code{\link{ez.replace}}, \code{\link{ez.replacewhen}}, \code{\link{ez.2label}}, \code{\link{ez.factorname}}, \code{\link{ez.strreplace}}, \code{\link{ez.strrev}}, \code{\link{ez.regexprep}}, \code{\link{ez.regexprepi}}
#' @export
ez.strreplace = function (x, pattern, replacement, once = FALSE){
    if (once) {
        sub(pattern, replacement, x, fixed = TRUE)
    }
    else {
        gsub(pattern, replacement, x, fixed = TRUE)
    }
}

#' replace string or string vectors using regular expression (case sensitive)
#' @param x a string or a vector of strings
#' @param pattern the regular expression to look for
#' @param replacement the replacement
#' @param ignore.case ignore the difference between upper and lower case
#' @param once TRUE replaces the first match only, FALSE all matches
#' @seealso \code{\link{ez.strreplace}}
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

#' replace string or string vectors using regular expression (case insensitive)
#' @inheritParams ez.regexprep
#' @seealso \code{\link{ez.strreplace}}
#' @export
ez.regexprepi = function (x, pattern, replacement, ignore.case = TRUE, once = FALSE){
    ez.regexprep(x, pattern, replacement, ignore.case, once)
}

#' mimic python join, supports vectorization, wrapper of \code{\link{paste}}
#' @param sep default is nothing
#' @param ... strings or vectors to join
#' @examples
#' ez.join('','a',' x ','b') # "a x b"
#' @export
ez.join = function(sep='',...){
    paste(...,sep=sep)
}

#' wrapper of \code{\link{cat}}, cat(x, "\\n", sep="")
#' @details do not use R \code{\link{print}}, not actually printing \\n
#' @param x a single character vector, other types will be auto converted with as.character() by cat()
#' \cr        ez.print(factor(4:5))        --> 12
#' \cr        ez.print(c(pi,'=',3))        --> 3.14159265358979=3
#' \cr        ez.print(c('var','\\t','p')) --> var\\tp
#' @param file filepath, default ''=print to console only; if provided, save to a file and print to console
#' @param append T/F
#' @param sep default empty. a character vector of strings to append after each element.
#' @param fill a logical or (positive) numeric controlling how the output is
#' broken into successive lines. If FALSE (default), only newlines created
#' explicitly by "\\n" are printed. Otherwise, the output is broken into lines
#' with print width equal to the option width if fill is TRUE, or the value of
#' fill if this is numeric. Non-positive fill values are ignored, with a
#' warning.
#' @param labels character vector of labels for the lines printed. Ignored if fill is FALSE.
#' @return each print generates a new line automatically
#' @examples
#' # cat("hello","world",file="output.txt",sep="\n",append=TRUE)
#' @seealso \code{\link{sprintf}}, \code{\link{ez.log}}, \code{\link{ez.join}}
#' @export
# above \\ used, because of Rd compilation, not because the actual syntax
ez.print = function(x, file = '', append = TRUE, sep='', fill = FALSE, labels = NULL){
    if (file!='') cat(x, "\n", file=file, sep=sep, fill=fill, labels=labels, append=append)
    cat(x, "\n")
}

#' colorful print
#' @param text what to print
#' @param color string, eg, bold, italic, underline, strikethrough, black, red, green, yellow, blue, magenta, cyan, white, silver, bgWhite, bgGreen, bgCyan etc
#' @export
ez.pprint = function(text,color='green') {
    paint = getExportedValue("crayon", color)
    cat(paint(paste0(text, "\n")), sep="")
}
