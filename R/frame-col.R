# columns of a data frame: show, select, order, rename, delete, clean their values

#' work with columns: show, select, order, rename or delete them
#' @name ez.col
#' @details
#' \tabular{ll}{
#'  \code{ez.colnames(d)} \tab shows the names of all columns\cr
#'  \code{ez.colsel(d, "q1:q10")} \tab finds out which columns a selection means, and gives their names, not the data\cr
#'  \code{ez.colorder(d, "age first")} \tab moves or sorts columns\cr
#'  \code{ez.colrn(d, c(old="new"))} \tab renames columns, and always cleans the names\cr
#'  \code{ez.colrm(d, "age")} \tab deletes columns\cr
#'  \code{\link{ez.compute}(d, b=a*2)} \tab adds a column or changes its values\cr
#'  \code{\link{ez.colvalues}(d, "id")} \tab cleans the values: upper case, no zeros at the start\cr
#' }
#' All functions of ezR with an argument for columns understand the same selections, because they use ez.colsel.
#' @param df a data frame
#' @param col the columns: NULL=all (ez.colrm: those that are completely empty or NA), or
#' \cr names: c("sample_num","mother_num")
#' \cr numbers: 1:4, or c(2,1,3) for this order
#' \cr one text with what one would write in dplyr::select():
#' \cr 'col1:col3', 'col3:col5, col7:col8', '1, col3:col5'
#' \cr '-(col1:col3)', '-c(col1,col5)' for all others
#' \cr "starts_with('q')", "contains('age')", "where(is.numeric)"
#' \cr only ez.colrm: a decimal number less than 1 deletes the columns with a smaller share of non-missing values,
#' eg, 0.85 keeps those with at least 85\% data, 0.9999 only those without missing values
#' @param ... passed to \code{\link[dplyr]{select}}
#' @param ord the new order:
#' \cr text like "v17, v18 before v3; v6, v16 last; v5 first": the columns to move, then before or after with a column, or first or last.
#' Columns are separated by commas or spaces, several moves by ;
#' \cr 'az' or 'za' for alphabetical order or the reverse
#' \cr all names (or numbers) in the new order
#' \cr With col, only these columns are put in order, after all others at the end
#' @param new the new names:
#' \cr c(old="new") for one or several columns, eg, c(wt="weight", cyl="cylinders")
#' \cr c("id","age","sex") without old names: for all columns (or those in col), in their order
#' \cr a function that changes names, such as tolower
#' \cr NULL only cleans the names
#' \cr After that the names are always cleaned, also those of the columns that are not renamed (with col, only these columns): spaces and punctuation
#' become sep, but not at the start and the end, and every name is made unique (a_b, a_b_2). A name that is then empty or starts with a number gets an X before it
#' @param sep what cleaning writes instead of spaces and punctuation, including . and _: "_" makes Sepal_Length of Sepal.Length, "." the reverse
#' @param print2scr print what is deleted, and which names do not exist
#' @return ez.colnames and ez.colsel: names. ez.colsel gives NULL if nothing fits a pattern, but an error for a name that does not exist.
#' \cr The others: a new data frame, the old one does not change
#' @note In ez.colrn the old name comes first, unlike in \code{\link[dplyr]{rename}}. ez.colrm ignores names that do not exist, the others stop.
#' @examples
#' ez.colnames(iris)
#'
#' ez.colsel(iris, c(2,1))
#' ez.colsel(iris, "Sepal.Width:Petal.Width")
#' ez.colsel(iris, "-(Sepal.Length:Petal.Length)")
#' ez.colsel(iris, "starts_with('Sepal')")
#' # in a regular expression, write four backslashes instead of two
#' ez.colsel(iris, 'matches("^Sepal\\\\.L")')
#'
#' names(ez.colorder(iris, "Species first; Petal.Width before Sepal.Length"))
#' names(ez.colorder(iris, "az"))
#' names(ez.colorder(iris, "za", col=1:2))    # Petal.Length Petal.Width Species Sepal.Width Sepal.Length
#'
#' names(ez.colrn(mtcars, c(wt="weight", cyl="cylinders")))
#' names(ez.colrn(data.frame(a=1, b=2), c("x","y")))
#' names(ez.colrn(iris, tolower))
#' names(ez.colrn(iris, function(name) gsub("Sepal", "S", name)))    # "S_Length" "S_Width" etc
#' d = data.frame("Age (Years)"=1, "a b"=2, "a-b"=3, check.names=FALSE)
#' names(ez.colrn(d))                         # "Age_Years" "a_b" "a_b_2"
#' names(ez.colrn(d, tolower))                # "age_years" "a_b" "a_b_2"
#' names(ez.colrn(d, c("a b"="my text")))     # "Age_Years" "my_text" "a_b"
#' names(ez.colrn(d, sep="."))                # "Age.Years" "a.b" "a.b_2"
#'
#' names(ez.colrm(airquality, c("Month","Day")))
#' names(ez.colrm(airquality, "Ozone:Wind"))
#' names(ez.colrm(airquality, 0.85))    # without Ozone
#' @eval .see.dplyr()
#' @family data transformation functions
NULL

#' @rdname ez.col
#' @export
ez.colnames = function(df) colnames(df)

#' @rdname ez.col
#' @export
ez.colsel = function(df,col=NULL, ...) {
    # optimize for big df or long col
    if (is.null(col)) {
        result = colnames(df)
    } else if (all(col %in% colnames(df))) {
        result = col
    } else if (is.numeric(col)) {
        result = colnames(df)[col]
    } else {
        df = df[1,,drop=FALSE]
        # the string is what one would write in dplyr::select()
        result = colnames(dplyr::select(df, !!str2lang(sprintf('c(%s)',toString(col))), ...))
    }

    # note length(NULL) is 0
    if (length(result)==0) result=NULL
    return(result)
}

#' @rdname ez.col
#' @export
ez.colorder = function(df, ord, col=NULL) {
    .stop.duplicated.cols(df)
    cols = ez.colsel(df, col); others = setdiff(colnames(df), cols)
    if (identical(ord,'az') || identical(ord,'za')) {
        ord = sort(cols, decreasing=ord=='za')
    } else if (is.character(ord) && length(ord)==1 && !(ord %in% cols)) {
        ord = .col.moves(cols, ord)
    } else if (is.numeric(ord)) {
        ord = cols[ord]
    }
    wrong = list('Not a column'=setdiff(ord, cols), 'Left out'=setdiff(cols, ord), 'Twice'=unique(ord[duplicated(ord)]))
    wrong = wrong[lengths(wrong)>0]
    if (length(wrong)) stop(sprintf('ord must have each column once. %s', paste0(names(wrong), ': ', vapply(wrong, toString, ''), collapse='. ')))
    return(df[c(others, ord)])
}

# the names cols after moves such as "a, b after c; d first"
.col.moves = function(cols, text) {
    # modified from http://stackoverflow.com/questions/12544888/
    for (move in strsplit(text, ';', fixed=TRUE)[[1]]) {
        words = strsplit(trimws(move), '[,[:space:]]+')[[1]]; words = words[words!='']; n = length(words)
        if (n==0) next
        to = if (n>2 && words[n-1] %in% c('before','after')) words[n]
        if (is.null(to) && !(n>1 && words[n] %in% c('first','last')))
            stop(sprintf('not a move: "%s". Write, eg, "a, b after c", "a before c", "a first" or "a last"', trimws(move)))
        place = words[n-length(to)]; moved = unique(words[seq_len(n-length(to)-1)])
        unknown = setdiff(c(moved,to), cols)
        if (length(unknown)) stop(sprintf('not a column: %s', toString(unknown)))
        if (any(to %in% moved)) stop(sprintf('cannot move %s next to itself', to))
        rest = setdiff(cols, moved)
        cols = append(rest, moved, switch(place, first=0, last=length(rest), before=match(to,rest)-1, after=match(to,rest)))
    }
    cols
}

#' @rdname ez.col
#' @export
ez.colrn = function(df, new=NULL, sep='_', col=NULL) {
    old = colnames(df); at = which(old %in% ez.colsel(df, col))
    result = old
    if (!is.null(new)) {
        by.fun = is.function(new)
        if (by.fun) new = unname(new(old[at]))
        if (!is.character(new) || anyNA(new)) stop('new must be names or a function that makes names')
        if (is.null(names(new))) {
            if (length(new)!=length(at)) stop(sprintf('%d new names for %d columns. To rename only some: c(old="new")', length(new), length(at)))
            result[at] = new
        } else {
            unknown = setdiff(names(new), old[at])
            if (length(unknown)) stop(sprintf('not a column: %s', toString(dQuote(unknown,FALSE))))
            hits = old %in% names(new)
            result[hits] = new[old[hits]]
        }
        twice = setdiff(result[duplicated(result)], old[duplicated(old)])
        if (length(twice) && !by.fun) stop(sprintf('two columns would have the same name: %s', toString(twice)))
    }
    result[at] = .clean.names(result[at], sep, result[-at])
    colnames(df) = result
    return(df)
}

# names without spaces and punctuation, different from each other and from those in taken
.clean.names = function(names, sep, taken) {
    marks = '[[:space:][:punct:]]+'
    result = gsub(marks, sep, gsub(sprintf('^%s|%s$',marks,marks), '', names, perl=TRUE), perl=TRUE)
    result = sub('^(?=[0-9]|$)', 'X', result, perl=TRUE)
    # names that were clean already come first, so that they stay as they are
    for (i in order(result!=names)) {
        name = result[i]; n = 1
        while (result[i] %in% taken) {n = n+1; result[i] = paste0(name,'_',n)}
        taken = c(taken, result[i])
    }
    result
}

#' @rdname ez.col
#' @export
ez.colrm = function(df, col=NULL, print2scr=TRUE) {
    if (is.null(col)) {
        # cols all empty or all NA
        # https://stackoverflow.com/a/29269139/2292993
        is.useless = function(v) all(is.na(v)) || all(as.character(v) %in% "")
        gone = names(df)[vapply(df, is.useless, NA)]
        text = 'cols removed that contain all empty or NAs'
    } else if (length(col)==1 && is.numeric(col) && !is.integer(col) && col<1) {
        gone = names(df)[colMeans(!is.na(df))<col]
        text = 'cols removed less than the least non-missing rate'
    } else {
        # col not exist, cannot be selected, just skip
        col = tryCatch(ez.colsel(df,col), error=function(e) col)
        lost = setdiff(col, colnames(df))
        if (length(lost) && print2scr) cat(sprintf('no such column: %s\n', toString(lost)))
        gone = intersect(col, colnames(df))
        text = 'columns deleted'
    }
    if (length(gone)>0) {
        if (print2scr) cat(sprintf('%s\n\n%d %s\n', toString(gone), length(gone), text))
        df[gone] = NULL
    }
    return(df)
}

#' clean the values of text columns: upper or lower case, without zeros at the start, eg, for ids
#' @details Only text and factors change. Their value labels are removed.
#' @param x a data frame or a vector
#' @param col the columns if x is a data frame, evaluated by \code{\link{ez.colsel}}. NULL=all columns
#' @param procedures one or more of 'toupper', 'tolower', 'removeleading0' ("007a" becomes "7a", but "0" and "0.5" stay)
#' @return a new data frame or vector
#' @examples
#' ez.colvalues(c("007a","0"))    # "7A" "0"
#' @seealso \code{\link{ez.colrn}} for the names of columns, \code{\link{ez.trim}}, \code{\link{ez.2na}}
#' @export
ez.colvalues = function(x, col=NULL, procedures=c('toupper','removeleading0')) {
    .each.col(x, col, function(e) {
        if (is.numeric(e) || is.logical(e) || is.date(e)) return(e)
        factored = is.factor(e)
        if (factored) {e=as.character(e)}

        if ('toupper' %in% procedures) e = toupper(e)
        if ('tolower' %in% procedures) e = tolower(e)
        if ('removeleading0' %in% procedures) e = sub('^0+(?=[^.])','',e,perl=TRUE)  # not the only 0, nor that of 0.5

        if (factored) {e=as.factor(e)}
        ez.labelval(e,"")
    })
}
