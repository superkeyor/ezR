# simple data types: numbers, vectors, matrices

#' not in
#' @name not_in
#' @param x the values to look for
#' @param table the values to look in
#' @export
# https://stackoverflow.com/questions/5831794/opposite-of-in
`%!in%` = function (x, table) is.na(match(x, table, nomatch=NA_integer_))

#' not
#' @export
not = `!`

#' and
#' @export
and = `&`

#' or
#' @export
or = `|`

#' switch the names and values of a named vector, so that names->values, values->names
#' @param x a named vector
#' @return a new named vector, if input is NULL or not named vector, return the inital input vector direclty.
#' @export
ez.flipflop = function(x){
    # is.null(names(NULL)) -> TRUE
    if (is.null(names(x))) return(x)
    theNames = names(x)
    theValues = unname(x)
    names(theNames) = theValues
    return(theNames)
}

#' alias of \code{\link{class}}
#' @export
ez.typeof = class

#' alias of \code{\link{Sys.sleep}}, in seconds
#' @param ... passed to \code{\link{Sys.sleep}}
#' @seealso \code{\link{ez.pause}}
#' @export
ez.sleep = function(...) Sys.sleep(...)

#' Empty Value
#'
#' Rails-inspired helper that checks if vector values are "empty", i.e. if it's: \code{NULL}, zero-length, \code{NA}, \code{NaN}, \code{FALSE}, an empty string. Note that unlike its native R \code{is.<something>} sibling functions, \code{is.empty} is vectorised (hence the "values").
#' @param x an object to check its emptiness
#' @param trim trim whitespace? (\code{TRUE} by default)
#' @param ... additional arguments for \code{\link{sapply}}
#' @return a logical vector (vectorized).
#' @note copied from https://cran.r-project.org/web/packages/rapportools/index.html
#' @examples
#' \dontrun{
#' is.empty(NULL)     # [1] TRUE
#' is.empty(c())      # [1] TRUE
#' is.empty(NA)       # [1] TRUE
#' is.empty(NaN)      # [1] TRUE
#' is.empty("")       # [1] TRUE
#' is.empty(0)        # [1] TRUE --> (\code{0} jerry changed to FALSE)
#' is.empty(0.00)     # [1] TRUE --> (\code{0} jerry changed to FALSE)
#' is.empty("    ")   # [1] TRUE
#' is.empty("foobar") # [1] FALSE
#' is.empty("    ", trim = FALSE)    # [1] FALSE
#' # is.empty is vectorised!
#' all(is.empty(rep("", 10)))        # [1] TRUE
#' all(is.empty(matrix(NA, 10, 10))) # [1] TRUE
#' }
#' @export
ez.is.empty = function(x, trim = TRUE, ...) {
    vgsub = function(pattern, replacement, x, ...){
        for(i in 1:length(pattern))
            x = gsub(pattern[i], replacement[i], x, ...)
        x
    }

    trim.space = function(x, what = c('both', 'leading', 'trailing', 'none'), space.regex = '[:space:]', ...){
        if (missing(x))
            stop('nothing to trim spaces to =(')
        re = switch(match.arg(what),
                     both     = sprintf('^[%s]+|[%s]+$', space.regex, space.regex),
                     leading  = sprintf('^[%s]+', space.regex),
                     trailing = sprintf('[%s]+$', space.regex),
                     none     = {
                         return (x)
                     })
        vgsub(re, '', x, ...)
    }

    if (length(x) <= 1) {
        if (is.null(x))
            return (TRUE)
        if (length(x) == 0)
            return (TRUE)
        if (is.na(x) || is.nan(x))
            return (TRUE)
        if (is.character(x) && nchar(ifelse(trim, trim.space(x), x)) == 0)
            return (TRUE)
        if (is.logical(x) && !isTRUE(x))
            return (TRUE)
        # jerry: not use this
        # if (is.numeric(x) && x == 0)
        #     return (TRUE)
        return (FALSE)
    } else
        sapply(x, ez.is.empty, trim = trim, ...)
}

#' check numeric
#' @description check if a str obj is actually numeric
#' @param x a str vector, or a factor of str vector, or numeric vector. x will be coerced and trimws.
#' @param na.as.true whether NA (including actual NA and na.strings) will be treated as numeric like
#' @param na.strings case sensitive strings that will be treated to NA.
#' @return a logical vector (vectorized).
#' @note Using regular expression
#' \cr TRUE for any actual numeric c(3,4,5,9.9) or c("-3","+4.4",   "-42","4L","9L",   "1.36e4","1.36E4",    NA, "NA", "","NaN", NaN):
#' \cr positive or negative numbers with no more than one decimal c("-3","+4.4") OR
#' \cr positive or negative integers (e.g., c("-42","4L","39L")) OR
#' \cr positive or negative numbers in scientific notation c("1.36e4","1.36e-4","1.36e+4","1.36E4")
#' \cr NA, or na.strings
#' @export
ez.is.numeric.like = function(x,na.as.true=TRUE,na.strings=c('','.','NA','na','N/A','n/a','NaN','nan')){
    x = trimws(x,'both')
    x[x %in% na.strings] = NA_character_
    # https://stackoverflow.com/a/21154566/2292993
    result = grepl("^[\\-\\+]?[0-9]+[\\.]?[0-9]*$|^[\\-\\+]?[0-9]+[L]?$|^[\\-\\+]?[0-9]+[\\.]?[0-9]*[eE][\\-\\+]?[0-9]+$|^[\\-\\+]?\\.[0-9]+([eE][\\-\\+]?[0-9]+)?$",x,perl=TRUE)
    if (na.as.true) result = result | is.na(x)
    return((result))
}

#' convert a column (or all columns) in a data frame, or a vector into numeric type, call type.convert or as.numeric
#' @details Both value and variable label attributes will be removed when converting variables to characters.
#' @details see \url{http://stackoverflow.com/a/22701462/2292993}
#' @param x a character vector, data frame, list, or a factor
#' @param col internally evaluated by eval('dplyr::select()')()
#' \cr        if x is a data frame, col is specified (e.g., "cond"), convert that col only
#' \cr        if x is a data frame, col is unspecified (i.e., NULL default), convert all cols in x
#' \cr        if x is not a data frame, col is ignored
#' @param force T/F. a string vec/col that only has string of num or na.strings, eg c('1','2')->c(1,2) will always become num.
#' \cr If T, convert everything (factor, etc) to character first then to numeric (no warning for NA coerce). Otherwise factor untouched, factor(1:2)->factor(1:2)
#' \cr See example for more
#' @param na.strings case sensitive strings that will be coverted to NA even if force=F. The function will NOT do a trimws(x,'both') before conversion, supposedly up to this step, spaces have already been trimmed.
#' @param print2scr print what is done
#' @param ... passed to \code{\link[utils]{type.convert}}
#' @return a converted vector, data frame
#' \cr with \code{\link{ez.2value}} if x is a factor with chars, will be converted to 1 2 3 etc, see its example
#' \cr \code{\link{ez.num}} keeps the same char as is
#' @examples
#' ez.num(c(1,2,3,NA),force=T)                        # -> c(1,2,3,NA), no change, directly pass through
#' ez.num(c(1,2,3,NA),force=F)                        # -> c(1,2,3,NA), no change, directly pass through
#'
#' ez.num(c('1','2','3',NA),force=F)                  # -> c(1,2,3,NA)
#' ez.num(c('1','2','3',NA),force=T)                  # -> c(1,2,3,NA)
#' ez.num(c('1','','NA',"N/A",NA),force=F)            # -> c(1,NA,NA,NA,NA)  # na.strings treated as NA even if force=F
#' ez.num(c('1','','NA',"N/A",NA),force=T)            # -> c(1,NA,NA,NA,NA)
#'
#' ez.num(c('1','N/A','a',"NA",NA),force=F)           # -> same vector # more than na.strings
#' ez.num(c('1','N/A','a',"NA",NA),force=T)           # -> c(1,NA,NA,NA,NA)
#'
#' ez.num(factor(c(1,2,3,NA)),force=F)                # -> factor [1,2,3,NA]
#' ez.num(factor(c(1,2,3,NA)),force=T)                # -> c(1,2,3,NA)
#' ez.num(factor(c('1','2','3',NA)),force=F)          # -> factor [1,2,3,NA]
#' ez.num(factor(c('1','2','3',NA)),force=T)          # -> c(1,2,3,NA)
#' ez.num(factor(c('1','','NA',"N/A",NA)),force=F)    # -> factor ['1','','NA',"N/A",NA]
#' ez.num(factor(c('1','','NA',"N/A",NA)),force=T)    # -> c(1,NA,NA,NA,NA)
#'
#' ez.num(factor(c('1','N/A','a',"NA",NA)),force=F)   # -> same factor # more than na.strings
#' ez.num(factor(c('1','N/A','a',"NA",NA)),force=T)   # -> c(1,NA,NA,NA,NA)
#'
#' d <- data.frame(char = letters[1:5],
#'                 fake_char = as.character(1:5),
#'                 fac = factor(1:5),
#'                 char_fac = factor(letters[1:5]),
#'                 mixed_char = c(1,2,'N/A','4','f'),
#'                 num = 1:5, stringsAsFactors = FALSE)
#' #   char fake_char fac char_fac mixed_char num
#' # 1    a         1   1        a          1   1
#' # 2    b         2   2        b          2   2
#' # 3    c         3   3        c        N/A   3
#' # 4    d         4   4        d          4   4
#' # 5    e         5   5        e          f   5
#' sapply(d, class)
#' #        char   fake_char         fac    char_fac  mixed_char         num
#' # "character" "character"    "factor"    "factor" "character"   "integer"
#' sapply(ez.num(d), class)
#' #        char   fake_char         fac    char_fac  mixed_char         num
#' # "character"   "integer"    "factor"    "factor" "character"   "integer"
#' ez.num(d,col=NULL,force=F)
#' ez.num(d,col=NULL,force=T)
#' ez.num(d,col=c("char","mixed_char"),force=F)
#' ez.num(d,col=c("char","mixed_char"),force=T)
#' @seealso \code{\link{ez.2value}}
#' @family data transformation functions
#' @export
ez.num = function(x, col=NULL, force=FALSE, print2scr=TRUE, na.strings=c('-','','.','NA','na','N/A','n/a','NaN','nan'), ...){
    convert = function(e) {
        # http://stackoverflow.com/a/22701462/2292993
        # as.numeric(factor(5:10)) # not what you'd expect
        # protect factor, not converted unless force
        if (force && (is.factor(e) || is.character(e))) return(suppressWarnings(as.numeric(as.character(e))))
        # type.convert() takes only character, not factor, numeric, logic
        if (!is.character(e) || !all(ez.is.numeric.like(e,na.strings=na.strings))) return(e)
        e = utils::type.convert(e, as.is=TRUE, na.strings=na.strings, ...)
        # type.convert converts NAs only to logic, I would like NA numeric
        if (is.logical(e) && all(is.na(e))) as.numeric(e) else e
    }
    # maybe to do to improve the codes for list, right now, I do not really care about list
    if (is.list(x) && !is.data.frame(x)) x = as.character(unlist(x))
    result = .each.col(x, col, convert)

    if (print2scr) {
        newNAs = ez.count(result) - ez.count(x)
        if (newNAs>0) ez.pprint(sprintf('%d NAs introduced when converting to num', newNAs))
    }
    return(result)
}

#' convert a column (or all columns) in a data frame, or a vector into character type, call as.character
#' @details Both value and variable label attributes will be removed when converting variables to characters.
#' @param x a data frame or a vector/col
#' @param col internally evaluated by eval('dplyr::select()')()
#' \cr        if x is a data frame, col is specified (e.g., "cond"), convert that col only
#' \cr        if x is a data frame, col is unspecified (i.e., NULL default), convert all cols in x
#' \cr        if x is a data frame, col is NA (a special case), convert all numeric NAs to character NAs, for bind_rows. see https://github.com/tidyverse/dplyr/issues/2584
#' \cr        if x is not a data frame, col is ignored
#' @return a character vector or a data frame with changed col(s)
#' @note ez.2char only coverts factor, ez.str coverts all types, both use as.character
#' @seealso \code{\link{ez.2char}}
#' @family data transformation functions
#' @export
ez.str = function(x, col=NULL){
    if (is.data.frame(x) && length(col)==1 && is.na(col)) {
        # convert all numeric NAs to character NAs, for bind_rows
        # https://github.com/tidyverse/dplyr/issues/2584
        return(.each.col(x, NULL, function(e) if (is.numeric(e) && anyNA(e)) as.character(e) else e))
    }
    .each.col(x, col, function(e) as.character(e))
}

#' alias of \code{\link{ceiling}}
#' @export
ez.ceil = ceiling

#' alias of \code{\link{floor}}
#' @export
ez.floor = floor

#' alias of \code{\link{trunc}}
#' @export
ez.fix = trunc

#' alias of \code{\link{round}}
#' @export
ez.round = round

#' quotient
#' @param m dividend
#' @param n divider
#' @examples
#' # 11 is given as the dividend and 5 the divider, (ie, 11 divided by 5, or divide 11 by 5), then 2(quotient) and 1(remainder).
#' @seealso \code{\link{ez.remainder}}
#' @export
ez.quotient = function (m,n) {
    return(m%/%n)
}

#' remainder
#' @param m dividend
#' @param n divider
#' @examples
#' # 11 is given as the dividend and 5 the divider, (ie, 11 divided by 5, or divide 11 by 5), then 2(quotient) and 1(remainder).
#' @seealso \code{\link{ez.quotient}}
#' @export
ez.remainder = function (m,n){
    return(m%%n)
}

#' similar to python range (python: left inclusive, right exclusive), wrapper of \code{\link{seq}}, may also consider 1:3
#' @param start the first number
#' @param stop the last number
#' @param step the distance between numbers
#' @return a vector (both ends inclusive)
#' @examples
#' ez.range(1,3) # 1 2 3, equivalent to 1:3
#' @export
ez.range = function(start, stop, step=1){seq(start, stop, by=step)}

#' linspace
#' @param start the first number
#' @param stop the last number
#' @param n number of points
#' @export
ez.linspace = function(start, stop, n){
    seq(start, stop, length=n)
}

#' replicate a matrix, n * n (if m not provided) or n * m
#' @param x a numeric vector or matrix
#' @param n number of copies vertically
#' @param m number of copies horizontally
#' @export
ez.repmat = function(x, n, m = n) {
    if (length(x) == 0) return(c())
    if (!is.numeric(x) && !is.complex(x))
        stop("Argument 'a' must be a numeric or complex.")
    if (is.vector(x))
        x = matrix(x, nrow = 1, ncol = length(x))
    if (!is.numeric(n) || !is.numeric(m) ||
        length(n) != 1 || length(m) != 1)
        stop("Arguments 'n' and 'm' must be single integers.")
    n = max(floor(n), 0)
    m = max(floor(m), 0)
    if (n <= 0 || m <= 0)
        return(matrix(0, nrow = n, ncol = m))

    matrix(1, n, m) %x% x  # Kronecker product
}

#' reshape matrix
#' @param x a matrix or a vector
#' @param n number of rows
#' @param m number of columns
#' @return ez.reshape(x, n, m) returns the n-by-m matrix whose elements are taken column-wise from x.
#' \cr An error results if x does not have n*m elements. If m is missing, it will be calculated from n and the size of x.
#' @export
ez.reshape = function (x, n, m){
    if (missing(m))
        m = length(x)%/%n
    if (length(x) != n * m)
        stop("'x' does not have n*m elements")
    dim(x) = c(n, m)
    return(x)
}

#' apply array function, wrapper of mapply
#' @param fun a function
#' @param ... one or more arrays of the same size, whose elements are the arguments of fun
#' @seealso consider using \code{\link[dplyr]{mutate}}, eg beta = mutate(beta, Gr=substr(ez.trim(Gr),1,1))
#' @export
ez.arrayfun = function(fun, ...){
    dots = list(...)
    if (length(dots) < 1)
        stop("Empty list of arrays: Rsult cannot be computed.")
    d = dim(dots[[1]])
    r = mapply(fun, ...)
    dim(r) = d
    return(r)
}

#' similar to matlab find, find non-zero in a vector
#' @param x logical input
#' @return index vector
#' @examples
#' ez.find(a>1)
#' @export
ez.find = function(x){
    which( if (is.logical(x)) x else x != 0, arr.ind = TRUE )
}

#' random number, alias of \code{\link{runif}}
#' @param ... passed to \code{\link{runif}}
#' @examples
#' runif(n, min = 0, max = 1)
#' # runif(n) generates n uniform random numbers between 0 and 1.
#' # runif(n, a, b) generates n uniform random numbers between a and b.
#' # Two standard normal variates with a mean of 42 and a standard deviation of 9: rnorm(2, mean=42, sd=9).
#' # A binomial variate: rbinom(1, size=6, prob=0.333)
#' # Five poisson variate: rpois(5, lambda=8)
#' # Nine gamma variates: rgamma(9, shape=4, rate=0.333)
#' # Sample(1:10, 3, replace=T) ->get integers
#' @export
ez.rand = function(...) runif(...)

#' replaces non-finite values (Inf, -Inf, NaN, NA) with \code{NA}s in array-like objects
#' @param x An array-like object, or vector
#' @return Returns \code{x} with non-finite values (Inf, -Inf, NaN, NA) replaced with \code{NA}s.
#' @note is.na() returns TRUE for both NA and NaN, however is.nan() return TRUE for NaN (0/0) and FALSE for NA.
#' \cr mean(c(NA,NA),na.rm=T)  ---> NaN, mean(c(NA,NA),na.rm=F) ---> NA  sum(c(NA,NA),na.rm=T)  ---> 0, sum(c(NA,NA),na.rm=F) ---> NA
#' @examples
#' ez.nan2na(Inf)
#' ez.nan2na(rep(c(0, -Inf, Inf, NA, NaN), 3))
#' ez.nan2na(matrix(c(0, Inf, -Inf, 0), 2, 2))
#' ez.nan2na(array(c(0, -Inf, Inf, 1, NaN), dim = c(2, 3, 4)))
#' ez.nan2na(ts(rep(c(0, -Inf, Inf), 2), frequency = 5))
#' # ez.nan2na(factor(c('ab','de'))) ez.nan2na(c('ab','de'))  # returns the original
#' @seealso \code{\link{is.finite}}, \code{\link{NA}}
#' @export
ez.nan2na = function(x) {
    if (is.character(x)) return(x)

    # https://cran.r-project.org/web/packages/cmrutils/index.html
    if(!is.null(x))
    {
        result = x
        result[!is.finite(result)] = NA
    }
    else {
        result = NULL
    }
    return(result)
}

#' replaces blank-ish elements of a factor or character vector to NA
#' @param x a vector of factor or character or any type
#' @param na.strings case sensitive strings that will be coverted to NA. The function will do a trimws(x,'both') before conversion. If NULL, do only trimws, no conversion to NA.
#' @return Returns a vector trimws (always for factor, character) and NA converted (if matching na.strings). Attributes will also be kept ('label','labels', 'value.labels').
#' @seealso \code{\link{ez.nan2na}}, \code{\link{ez.is.numeric.like}}, \code{\link{ez.num}}
#' @export
ez.blank2na = function(x,na.strings=c('','.','NA','na','N/A','n/a','NaN','nan')) {
    if (!is.factor(x) && !is.character(x)) return(x)
    clean.labels = function(labs) {
        if (is.null(labs)) return(NULL)
        if (is.character(labs)) labs[] = trimws(labs,'both')
        if (!is.null(names(labs))) names(labs) = trimws(names(labs),'both')
        # also remember to remove na.strings from value labels
        labs[! labs %in% na.strings]
    }
    lab = attr(x, 'label', exact = TRUE)
    labs1 = clean.labels(attr(x, 'labels', exact = TRUE))
    labs2 = clean.labels(attr(x, 'value.labels', exact = TRUE))
    if (! is.null(lab)) lab = trimws(lab,'both')

    factored = is.factor(x)
    # trimws will convert factor to character
    x = trimws(x,'both')
    x[x %in% na.strings] = NA
    # the levels will be reset here
    if (factored) x = factor(x)

    # NULL removes the attr, but '' results in empty attr
    attr(x, 'label') = lab
    attr(x, 'labels') = labs1
    attr(x, 'value.labels') = labs2
    return(x)
}
