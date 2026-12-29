# simple data types: numbers, vectors, matrices

#' which values are not in a table, the opposite of \code{\link{\%in\%}}
#' @name not_in
#' @param x the values to look for
#' @param table the values to look in
#' @return TRUE or FALSE for each element of x
#' @examples
#' c(1,5) %!in% 1:3    # FALSE TRUE
#' @export
# https://stackoverflow.com/questions/5831794/opposite-of-in
`%!in%` = function (x, table) is.na(match(x, table, nomatch=NA_integer_))

#' the operator ! as a function, eg, for a pipe
#' @examples
#' not(c(TRUE,FALSE))    # FALSE TRUE
#' @export
not = `!`

#' the operator & as a function, eg, for a pipe
#' @examples
#' and(c(TRUE,FALSE), TRUE)    # TRUE FALSE
#' @export
and = `&`

#' the operator | as a function, eg, for a pipe
#' @examples
#' or(c(TRUE,FALSE), FALSE)    # TRUE FALSE
#' @export
or = `|`

#' swap the names and values of a named vector
#' @param x a named vector
#' @return a new named vector. If x is NULL or has no names, x itself
#' @examples
#' ez.flipflop(c(a=1, b=2))    # c("1"="a", "2"="b")
#' @export
ez.flipflop = function(x){
    # is.null(names(NULL)) -> TRUE
    if (is.null(names(x))) return(x)
    theNames = names(x)
    theValues = unname(x)
    names(theNames) = theValues
    return(theNames)
}

#' class of an object, same as \code{\link{class}} (not \code{\link{typeof}})
#' @export
ez.typeof = class

#' wait for some seconds, same as \code{\link{Sys.sleep}}
#' @param ... passed to \code{\link{Sys.sleep}}
#' @seealso \code{\link{ez.pause}}
#' @export
ez.sleep = function(...) Sys.sleep(...)

#' check which values are empty: NULL, NA, NaN, FALSE, or text without characters
#' @details Works on each element of a vector or list. An object of length 0 is empty as well. The number 0 is not empty.
#' @param x an object
#' @param trim whether text that has only spaces is empty
#' @param ... passed to \code{\link{sapply}}
#' @return TRUE or FALSE for each element
#' @note modified from is.empty of the package rapportools, where 0 is empty. If that package is loaded after ezR, its version is used: write ezR::is.empty. See https://cran.r-project.org/web/packages/rapportools/index.html
#' @examples
#' is.empty(NULL)                  # TRUE
#' is.empty(NA)                    # TRUE
#' is.empty(FALSE)                 # TRUE
#' is.empty(0)                     # FALSE
#' is.empty("    ")                # TRUE
#' is.empty("    ", trim=FALSE)    # FALSE
#' is.empty("foobar")              # FALSE
#' all(is.empty(rep("", 10)))      # TRUE
#' @export
is.empty = function(x, trim = TRUE, ...) {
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
        sapply(x, is.empty, trim = trim, ...)
}

#' check which values are numbers, also when they are stored as text
#' @details Numbers are, eg:
#' \cr with or without sign and decimals: "-3", "+4.4", ".5"
#' \cr integers as R writes them: "-42", "4L"
#' \cr scientific notation: "1.36e4", "1.36E-4"
#' @param x a vector or a factor. Spaces around a value are ignored
#' @param na.as.true whether missing values, including na.strings, count as numbers
#' @param na.strings text that counts as missing, case sensitive
#' @return TRUE or FALSE for each element
#' @examples
#' is.numericlike(c("-3", "1.36e4", "4L", "a", "N/A", NA))                      # TRUE TRUE TRUE FALSE TRUE TRUE
#' is.numericlike(c("-3", "1.36e4", "4L", "a", "N/A", NA), na.as.true=FALSE)    # TRUE TRUE TRUE FALSE FALSE FALSE
#' @export
is.numericlike = function(x,na.as.true=TRUE,na.strings=c('','.','NA','na','N/A','n/a','NaN','nan')){
    x = trimws(x,'both')
    x[x %in% na.strings] = NA_character_
    # https://stackoverflow.com/a/21154566/2292993
    result = grepl("^[\\-\\+]?[0-9]+[\\.]?[0-9]*$|^[\\-\\+]?[0-9]+[L]?$|^[\\-\\+]?[0-9]+[\\.]?[0-9]*[eE][\\-\\+]?[0-9]+$|^[\\-\\+]?\\.[0-9]+([eE][\\-\\+]?[0-9]+)?$",x,perl=TRUE)
    if (na.as.true) result = result | is.na(x)
    return((result))
}

#' convert text that contains numbers to numbers, in a vector or in columns of a data frame
#' @details By default, text is converted only if all of its values are numbers or na.strings, and a factor never is.
#' With force=TRUE, text and factors are always converted, and what is not a number becomes NA.
#' \cr A converted column loses its variable label and value labels.
#' \cr See \url{http://stackoverflow.com/a/22701462/2292993}
#' @param x a character vector, data frame, list, or a factor
#' @param col the columns to convert if x is a data frame, evaluated by \code{\link{ez.colsel}}. NULL=all columns
#' @param force TRUE also converts factors, and text that is not all numbers
#' @param na.strings text that becomes NA, case sensitive. Spaces around a value are not removed before
#' @param print2scr print how many NAs are new
#' @param ... passed to \code{\link[utils]{type.convert}}
#' @return the converted vector or data frame
#' @examples
#' ez.num(c('1','2',NA))                          # c(1,2,NA)
#' ez.num(c('1','','N/A'))                        # c(1,NA,NA)
#' ez.num(c('1','N/A','a'))                       # no change, because of 'a'
#' ez.num(c('1','N/A','a'), force=TRUE)           # c(1,NA,NA)
#'
#' ez.num(factor(c('1','2',NA)))                  # no change
#' ez.num(factor(c('1','2',NA)), force=TRUE)      # c(1,2,NA)
#' ez.num(factor(c('5','a')), force=TRUE)         # c(5,NA), while ez.2value gives c(0,1)
#'
#' d = data.frame(char = letters[1:5],
#'                fake_char = as.character(1:5),
#'                fac = factor(1:5),
#'                char_fac = factor(letters[1:5]),
#'                mixed_char = c(1,2,'N/A','4','f'),
#'                num = 1:5, stringsAsFactors = FALSE)
#' sapply(d, class)
#' sapply(ez.num(d), class)                       # only fake_char changes
#' sapply(ez.num(d, force=TRUE), class)           # all are numeric, or integer
#' ez.num(d, col=c("char","mixed_char"), force=TRUE)
#' @seealso \code{\link{ez.2value}}, which turns a factor or text that is not a number into 0, 1, 2 etc
#' @family data transformation functions
#' @export
ez.num = function(x, col=NULL, force=FALSE, print2scr=TRUE, na.strings=c('-','','.','NA','na','N/A','n/a','NaN','nan'), ...){
    convert = function(e) {
        # http://stackoverflow.com/a/22701462/2292993
        # as.numeric(factor(5:10)) # not what you'd expect
        # protect factor, not converted unless force
        if (force && (is.factor(e) || is.character(e))) return(.put.labels(suppressWarnings(as.numeric(as.character(e))), .value.labels(e), ez.labelvar(e)))
        # type.convert() takes only character, not factor, numeric, logic
        if (!is.character(e) || !all(is.numericlike(e,na.strings=na.strings))) return(e)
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

#' convert to text, a vector or columns of a data frame
#' @details The variable label and value labels are removed.
#' @param x a data frame or a vector
#' @param col the columns to convert if x is a data frame, evaluated by \code{\link{ez.colsel}}. NULL=all columns
#' \cr NA (a special case) converts only the numeric columns that have missing values, for bind_rows, see https://github.com/tidyverse/dplyr/issues/2584
#' @return a character vector or a data frame with changed columns
#' @note \code{\link{ez.2char}} converts only factors, ez.str converts all types
#' @examples
#' ez.str(1:3)
#' ez.str(iris[1:3,], c("Sepal.Length","Species"))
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

#' round up to the next integer, same as \code{\link{ceiling}}
#' @export
ez.ceil = ceiling

#' round down to the next integer, same as \code{\link{floor}}
#' @export
ez.floor = floor

#' cut off the decimals, rounding toward 0, same as \code{\link{trunc}}
#' @export
ez.fix = trunc

#' round to a number of digits, same as \code{\link{round}}, where 0.5 becomes 0 (see \code{\link{round2}})
#' @export
ez.round = round

#' whole number of times that n fits into m, same as m \%/\% n
#' @param m dividend, the number to divide
#' @param n divisor, the number to divide by
#' @examples
#' ez.quotient(11, 5)     # 2
#' ez.remainder(11, 5)    # 1
#' @seealso \code{\link{ez.remainder}}
#' @export
ez.quotient = function (m,n) {
    return(m%/%n)
}

#' what is left when m is divided by n, same as m \%\% n
#' @param m dividend, the number to divide
#' @param n divisor, the number to divide by
#' @examples
#' ez.quotient(11, 5)     # 2
#' ez.remainder(11, 5)    # 1
#' @seealso \code{\link{ez.quotient}}
#' @export
ez.remainder = function (m,n){
    return(m%%n)
}

#' numbers from start to stop with a fixed step, wrapper of \code{\link{seq}}
#' @param start the first number
#' @param stop the last number, included if a step ends there (unlike range in python)
#' @param step the distance between numbers
#' @return a vector
#' @examples
#' ez.range(1,3)       # 1 2 3, the same as 1:3
#' ez.range(0,1,.25)
#' @seealso \code{\link{ez.linspace}}, which takes how many numbers instead of the step
#' @export
ez.range = function(start, stop, step=1){seq(start, stop, by=step)}

#' n equally spaced numbers from start to stop, like linspace in matlab
#' @param start the first number
#' @param stop the last number
#' @param n how many numbers
#' @return a vector
#' @examples
#' ez.linspace(0, 1, 5)    # 0 0.25 0.5 0.75 1
#' @seealso \code{\link{ez.range}}, which takes the step instead of how many numbers
#' @export
ez.linspace = function(start, stop, n){
    seq(start, stop, length=n)
}

#' repeat a matrix n times down and m times across, like repmat in matlab
#' @param x a numeric vector (as one row) or matrix
#' @param n number of copies vertically
#' @param m number of copies horizontally, the same as n by default
#' @return a matrix
#' @examples
#' ez.repmat(1:2, 2, 3)
#' @export
ez.repmat = function(x, n, m = n) {
    if (length(x) == 0) return(c())
    if (!is.numeric(x) && !is.complex(x))
        stop("Argument 'a' must be a numeric or complex.")
    # not is.vector, which is FALSE for a vector with labels
    if (is.null(dim(x)))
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

#' change the number of rows and columns of a matrix, like reshape in matlab
#' @param x a matrix or a vector
#' @param n number of rows
#' @param m number of columns, by default calculated from n and the size of x
#' @return a matrix with n rows and m columns, filled column by column with the elements of x
#' \cr An error if x does not have n*m elements
#' @examples
#' ez.reshape(1:6, 2)    # 2 rows, 3 columns
#' @export
ez.reshape = function (x, n, m){
    if (missing(m))
        m = length(x)%/%n
    if (length(x) != n * m)
        stop("'x' does not have n*m elements")
    dim(x) = c(n, m)
    return(x)
}

#' apply a function to each element of one or more arrays, like arrayfun in matlab, wrapper of \code{\link{mapply}}
#' @param fun a function
#' @param ... one or more arrays of the same size, whose elements are the arguments of fun
#' @return an array of the same size as the first one
#' @examples
#' ez.arrayfun(function(a,b) max(a,b), matrix(1:4,2), matrix(4:1,2))
#' @seealso for columns of a data frame, \code{\link[dplyr]{mutate}}
#' @export
ez.arrayfun = function(fun, ...){
    dots = list(...)
    if (length(dots) < 1)
        stop("Empty list of arrays: Rsult cannot be computed.")
    d = dim(dots[[1]])
    size = function(x) if (is.null(dim(x))) length(x) else dim(x)
    # mapply repeats the shorter one without a message
    if (!all(vapply(dots, function(x) identical(size(x), size(dots[[1]])), TRUE))) stop("the arrays must have the same size: ", toString(vapply(dots, function(x) paste(size(x), collapse="x"), "")))
    r = mapply(fun, ...)
    if (length(r) != prod(size(dots[[1]]))) stop("fun must return one value for each element")
    dim(r) = d
    return(r)
}

#' positions of the values that are TRUE or not 0, like find in matlab
#' @param x a logical or numeric vector, or a matrix
#' @return the positions, for a matrix a matrix with their rows and columns. NA is left out
#' @examples
#' x = c(1,5,3)
#' ez.find(x>2)    # 2 3
#' @export
ez.find = function(x){
    which( if (is.logical(x)) x else x != 0, arr.ind = TRUE )
}

#' random numbers between 0 and 1, or min and max, same as \code{\link{runif}}
#' @param ... passed to \code{\link{runif}}: how many, min, max
#' @examples
#' ez.rand(3)            # 3 numbers between 0 and 1
#' ez.rand(3, 10, 20)    # 3 numbers between 10 and 20
#' # other distributions
#' rnorm(2, mean=42, sd=9)             # normal
#' rbinom(1, size=6, prob=0.333)       # binomial
#' rpois(5, lambda=8)                  # poisson
#' rgamma(9, shape=4, rate=0.333)      # gamma
#' sample(1:10, 3, replace=TRUE)       # integers
#' @export
ez.rand = function(...) runif(...)

#' replace all kinds of missing values with NA: empty text, text such as "N/A", NaN, Inf, and your own codes such as 999
#' @details Text and factors: na.strings become NA, and spaces around the values are removed. Numbers: NaN, Inf and -Inf become NA.
#' \cr Labels are kept, except the value labels of what is now NA.
#' @param x a data frame, a vector, matrix or array
#' @param col the columns if x is a data frame, evaluated by \code{\link{ez.colsel}}. NULL=all columns
#' @param na.strings text that becomes NA, case sensitive, compared after spaces around it are removed. NULL only removes the spaces
#' @param na.values more values that become NA, eg, c(-99,999)
#' @param print2scr print how many values are replaced. NaN counts too
#' @return the changed data, of the same type
#' @note is.na() is TRUE for both NA and NaN, but is.nan() is TRUE for NaN (0/0) and FALSE for NA.
#' \cr Without any value, the mean is NaN and the sum is 0: mean(c(NA,NA),na.rm=TRUE), sum(c(NA,NA),na.rm=TRUE)
#' @examples
#' ez.2na(c(" a ", "", "N/A"))                     # "a" NA NA
#' ez.2na(c(" a ", "", "N/A"), na.strings=NULL)    # "a" "" "N/A"
#' ez.2na(c(1, NaN, Inf))                          # 1 NA NA
#' ez.2na(matrix(c(0, Inf, -Inf, 0), 2, 2))
#' d = data.frame(id=1:3, score=c(5,999,Inf), town=c("x","","NA"))
#' ez.2na(d)
#' ez.2na(d, "score", na.values=999)
#' @seealso \code{\link{ez.replace}} for one value, \code{\link{ez.replacewhen}} for a condition, \code{\link{ez.num}} for text to numbers, \code{\link{ez.dropna}}
#' @family data transformation functions
#' @export
ez.2na = function(x, col=NULL, na.strings=c('','.','NA','na','N/A','n/a','NaN','nan'), na.values=NULL, print2scr=TRUE) {
    if (is.data.frame(x)) {
        for (name in ez.colsel(x,col)) {
            old = x[[name]]; new = ez.2na(old, na.strings=na.strings, na.values=na.values, print2scr=FALSE)
            if (print2scr) .report.na(old, new, sprintf(' in column %s', name))
            x[[name]] = new
        }
        return(x)
    }
    if (is.null(x) || is.list(x)) return(x)
    old = x
    if (is.character(x) && !is.null(dim(x))) x[] = .blank2na(as.vector(x), na.strings)
    else if (is.character(x) || is.factor(x)) x = .blank2na(x, na.strings)
    else x = .nan2na(x)
    if (length(na.values)) {
        # the codes also lose their value labels
        labs = .value.labels(x)
        x[x %in% na.values] = NA
        if (is.factor(x)) x = ez.factordrop(x)
        if (any(labs %in% na.values)) x = .put.labels(x, labs[!labs %in% na.values], ez.labelvar(x))
    }
    if (print2scr) .report.na(old, x)
    return(x)
}

# how many values became NA
.report.na = function(old, new, where='') {
    n = sum(is.na(new) & (!is.na(old) | if (is.numeric(old)) is.nan(old) else FALSE))
    if (n>0) cat(sprintf('%5.0f values to NA%s\n', n, where))
}
