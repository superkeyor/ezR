# data frames: columns, rows, reshaping, duplicates, attributes

#' create a data frame, same as \code{\link{data.frame}}
#' @param ... passed to \code{\link{data.frame}}
#' @examples
#' ez.frame(sex=c("F","F","M"), height=c(69,64,72))
#' @export
ez.frame = function(...) data.frame(...)

#' create a small data frame to try things out
#' @return a data frame with 4 rows, and columns of text, factor, numbers, and missing values
#' @examples
#' ez.play()
#' @export
ez.play = function() {
    out = data.frame(AStrFac=c("hello","info","info","victory"),BStr=c("world","map","win","map"),FNum=c(3.400, -43.000, 0.123, -1.320),INum=c(9, 0, 2351, 101),Mix=c(NA,'ad',NA,329),Yam=c(19821123, 19821123, 30.102, NA),stringsAsFactors=TRUE)
    rownames(out)=c('a','b','c','d')
    out[['BStr']] = as.character(out[['BStr']])
    out
}

#' swap the rows and columns of a data frame
#' @details If the columns are of different types, all become text, as in a matrix.
#' @param x a data frame, or a list of vectors, where shorter ones are filled with NA
#' @param keep.names name of a new first column with the old column names. NULL=leave them out
#' @param make.names name or number of the column that has the new column names. NULL=V1, V2, V3 etc
#' @return a data frame, or for a list a list
#' @examples
#' ez.transpose(data.frame(a=1:2, b=3:4), keep.names="name")
#' ez.transpose(data.frame(item=c("x","y"), a=1:2, b=3:4), make.names="item")
#' @export
ez.transpose = function(x, keep.names=NULL, make.names=NULL) {
    cols = lapply(x, function(v) if (is.factor(v)) as.character(v) else as.vector(v))
    titles = if (!is.null(make.names)) as.character(cols[[make.names]])
    if (!is.null(make.names)) cols = cols[names(cols[make.names])!=names(cols)]
    n = max(0, lengths(cols))
    # c() gives all the same type
    values = matrix(do.call(c, unname(lapply(cols, `[`, seq_len(n)))), nrow=n)
    rows = lapply(seq_len(n), function(i) values[i,])
    if (!is.data.frame(x)) return(rows)
    names(rows) = if (is.null(titles)) paste0('V',seq_len(n), recycle0=TRUE) else titles
    if (!is.null(keep.names)) rows = c(stats::setNames(list(names(cols)),keep.names), rows)
    data.frame(rows, check.names=FALSE, stringsAsFactors=FALSE)
}

#' length: characters of a single text, elements of a vector, or rows of a data frame
#' @param x a vector or a data frame
#' @return a number:
#' \cr one text: how many characters. NA of type text gives NA
#' \cr several texts, and all other vectors: how many elements
#' \cr a data frame: how many rows
#' \cr a single NA: 0
#' @examples
#' ez.len("Hello")                # 5
#' ez.len(c("Hello","world!"))    # 2
#' ez.len(iris)                   # 150
#' @seealso \code{\link{ez.size}}, \code{\link{length}}, \code{\link{nchar}}
#' @export
ez.len = function(x) {
    if (is.character(x)) {
        # require('stringi')
        # return(stri_length(x))  # in case of stri_length(NA) = NA

        # if character vector with only one element, returns the number of characters in that item
        if (length(x)==1) {
            return(nchar(x))  # nchar(NA) = 2
        }
        # else a character vector with more than one element, returns the number of elements
        else {
            return(length(x))
        }
    }
    else if (is.data.frame(x)) {
        return(nrow(x))
    }
    else if (length(x)==1 && is.atomic(x) && is.na(x)) {
        return(0)
    }
    else {
        return(length(x))
    }
}

#' number of rows and columns of a data frame or matrix
#' @param x a data frame or a matrix
#' @param dim 1=rows, 2=columns, 3=both
#' @examples
#' ez.size(iris)       # 150 5
#' ez.size(iris, 1)    # 150
#' @seealso \code{\link{ez.len}}
#' @export
ez.size = function(x,dim=3) {
    if (dim == 3) {
        return(dim(x))
    } else if (dim == 1) {
        return(nrow(x))
    } else if (dim == 2) {
        return(ncol(x))
    }
}

#' row names of a data frame, same as \code{\link{row.names}}
#' @param df a data frame
#' @seealso \code{\link{ez.colnames}}, \code{\link{ez.reindex}}, \code{\link{ez.size}}
#' @export
ez.rownames = function(df) row.names(df)

#' turn repeated measures from columns into rows (long format)
#' @details For one or several measures that were each repeated, eg, BDI_Pre, BDI_Post, HAM_Pre, HAM_Post. \code{\link{ez.2wide}} with the same arguments does the reverse.
#' In SPSS syntax: 'Time(2) | Measure1(Pre1 Post1) | Measure2(Pre2 Post2) +/- Subject'
#' \cr The columns that were found are printed. If a measure has no column for a repetition, its values are NA there.
#' @param df a data frame
#' @param id column, or several columns together, that identify a row
#' @param indexname name of the new column that says which repetition it is, such as "session"
#' @param measure the measures:
#' \cr "BDI", or c("BDI","HAM"): finds the columns that start with this name and sep, eg, BDI_Pre and BDI_Post
#' \cr for columns with other names, a list with the columns of each new measure, in the order of index: list(BDI=c("depr1","depr_end"), HAM=c("h1","h2")).
#' Each is evaluated by \code{\link{ez.colsel}}, eg, list(item="q1:q10")
#' @param index values of the new column, eg, c("Pre","Post"). NULL=what comes after sep in the column names, or 1, 2, 3 for a list.
#' With names of measures, only the columns of these repetitions are used
#' @param drop columns to leave out, evaluated by \code{\link{ez.colsel}}
#' @param sep text between the name of the measure and the repetition in the column names, eg, "_" in BDI_Pre. "" for q1, q2
#' @param print2scr print which columns were found
#' @return a new data frame: first all rows of the first repetition. The new column with the repetition is a factor in the order of index, or a number.
#' \cr The labels are kept. A measure gets the variable label of its first column, and value labels only if those of its columns do not contradict each other
#' @examples
#' d = data.frame(id=1:3, BDI_Pre=c(20,25,30), BDI_Post=c(10,15,12))
#' d$HAM_Pre = c(9,8,7); d$HAM_Post = c(5,4,6)
#' ez.2long(d, "id", "session", c("BDI","HAM"))
#' ez.2long(d, "id", "session", "BDI", drop=c("HAM_Pre","HAM_Post"))
#' # any names
#' items = list(depression=c("BDI_Pre","BDI_Post"), anxiety=c("HAM_Pre","HAM_Post"))
#' ez.2long(d, "id", "session", items, c("before","after"))
#' @eval .see.dplyr()
#' @family data transformation functions
#' @export
ez.2long = function(df, id, indexname, measure, index=NULL, drop=NULL, sep='_', print2scr=TRUE){
    # not a tbl or data.table
    df = .haven.labels(as.data.frame(df))
    if (!is.null(drop)) df = df[setdiff(names(df), ez.colsel(df,drop))]
    id = ez.colsel(df, id)
    if (anyDuplicated(df[id])) stop(sprintf('%s must be different in each row', paste(id,collapse=' + ')))

    # the column of each measure (list) for each repetition, NA if there is none
    if (is.list(measure)) {
        if (is.null(names(measure)) || any(names(measure)=='')) stop("name the measures: list(BDI=c('BDI_Pre','BDI_Post'))")
        found = lapply(measure, function(col) ez.colsel(df,col))
        if (is.null(index)) index = seq_along(found[[1]])
        wrong = lengths(found)!=length(index)
        if (any(wrong)) stop(sprintf('%s: %d columns for %d repetitions', names(found)[wrong][1], lengths(found)[wrong][1], length(index)))
    } else {
        # the longest name first, so that BDI_sum_Pre belongs to BDI_sum if this is a measure as well as BDI
        free = setdiff(names(df), id); after = list()
        for (m in measure[order(-nchar(measure))]) {
            cols = free[startsWith(free, paste0(m,sep)) & nchar(free)>nchar(m)+nchar(sep)]
            after[[m]] = stats::setNames(cols, substring(cols, nchar(m)+nchar(sep)+1))
            if (!is.null(index)) after[[m]] = after[[m]][names(after[[m]]) %in% as.character(index)]
            if (!length(after[[m]])) stop(sprintf('no column %s%s%s', m, sep, if (is.null(index)) '...' else paste0(' followed by ',toString(index))))
            free = setdiff(free, after[[m]])
        }
        if (is.null(index)) {
            index = unique(unlist(lapply(after[measure], names)))
            # numbers, but not 01
            numbers = suppressWarnings(as.numeric(index)); if (identical(as.character(numbers), index)) index = numbers
        }
        found = lapply(after[measure], function(cols) unname(cols[as.character(index)]))
        none = index[Reduce(`&`, lapply(found, is.na))]
        if (length(none)) stop(sprintf('no measure has a column for %s', toString(none)))
    }
    if (anyDuplicated(index)) stop('index must be different for each repetition')
    keep = setdiff(names(df), unlist(found))
    taken = intersect(c(indexname,names(found)), keep)
    if (length(taken) || anyDuplicated(c(indexname,names(found)))) stop(sprintf('there is already a column %s', toString(taken)))
    if (print2scr) ez.pprint(paste0(sprintf('%s = %s', names(found), vapply(found, toString, '')), collapse='\n'))

    n = nrow(df)
    result = ez.labelcp(df[rep(seq_len(n),length(index)),keep,drop=FALSE], df)
    row.names(result) = NULL
    result[[indexname]] = rep(if (is.numeric(index)) index else factor(index,unique(index)), each=n)
    for (m in names(found)) {
        # bind_rows also combines different factors, and stops if one is text and the other a number
        parts = lapply(found[[m]], function(col) data.frame(value=if (is.na(col)) rep(NA,n) else df[[col]]))
        value = tryCatch(dplyr::bind_rows(parts)$value, error=function(e) stop(sprintf('%s: %s cannot be in one column, they are of different types', m, toString(found[[m]])), call.=FALSE))
        cols = found[[m]][!is.na(found[[m]])]
        labs = do.call(c, lapply(unname(cols), function(col) .value.labels(df[[col]])))
        labs = labs[!duplicated(paste(names(labs),labs,sep='\r'))]
        if (anyDuplicated(labs)) {
            ez.pprint(sprintf('%s: the value labels are removed, because %s have different ones for the same value', m, toString(cols)), 'red')
            labs = NULL
        }
        result[[m]] = .put.labels(value, labs, ez.labelvar(df[[cols[1]]]))
    }
    result
}

#' turn repeated measures from rows into columns (wide format)
#' @details \code{\link{ez.2long}} with the same arguments does the reverse. In SPSS syntax: 'SUBJID * Time [School] - Measure2'
#' @param df a data frame
#' @param id column, or several columns together, that identify a row of the result
#' @param indexname the column that says which repetition it is, such as "session". It is an error if an id has the same one twice
#' @param measure the columns with the measures, such as c("BDI","HAM"), evaluated by \code{\link{ez.colsel}}. NULL=all other columns
#' @param drop columns to leave out, evaluated by \code{\link{ez.colsel}}
#' @param sep text between the name of the measure and the repetition in the new names, eg, BDI_Pre
#' @return a new data frame with one row for each id. The labels are kept, each new column gets those of its measure
#' \cr Of columns that are not in measure, the value in the first row of each id is used, with a warning if others are different
#' @examples
#' d = data.frame(id=c(1,1,2,2), session=c("Pre","Post","Pre","Post"))
#' d$BDI = c(20,10,25,15); d$HAM = c(9,5,8,4)
#' ez.2wide(d, "id", "session", c("BDI","HAM"))    # id, BDI_Pre, HAM_Pre, BDI_Post, HAM_Post
#' @eval .see.dplyr()
#' @family data transformation functions
#' @export
ez.2wide = function(df, id, indexname, measure=NULL, drop=NULL, sep='_'){
    df = .haven.labels(as.data.frame(df))
    if (!is.null(drop)) df = df[setdiff(names(df), ez.colsel(df,drop))]
    id = ez.colsel(df, id); .check.col(df, indexname)
    measure = if (is.null(measure)) setdiff(names(df), c(id,indexname)) else ez.colsel(df, measure)
    if (anyNA(df[[indexname]])) stop(sprintf('%s has missing values: remove these rows first, eg, with ez.dropna(df,"%s")', indexname, indexname))
    twice = anyDuplicated(df[c(id,indexname)])
    if (twice) stop(sprintf('more than one row for %s', paste(c(id,indexname), vapply(df[twice,c(id,indexname)],as.character,''), sep='=', collapse=', ')))

    # the rows of each id
    first = !duplicated(df[id]); key = do.call(paste, c(unname(as.list(df[id])), sep='\r'))
    result = df[first,setdiff(names(df),c(indexname,measure)),drop=FALSE]
    varying = setdiff(names(result), id)
    varying = varying[!vapply(varying, function(col) identical(as.character(df[[col]]), as.character(result[[col]])[match(key,key[first])]), TRUE)]
    if (length(varying)) warning(sprintf('%s differs within %s, the first value is used. Add it to measure to keep all, or to drop', toString(varying), paste(id,collapse=' + ')))
    result = ez.labelcp(result, df)
    row.names(result) = NULL

    index = df[[indexname]]
    for (i in if (is.factor(index)) intersect(levels(index),index) else as.character(unique(index))) {
        rows = which(as.character(index)==i); rows = rows[match(key[first],key[rows])]
        for (m in measure) {
            name = paste0(m,sep,i)
            if (name %in% names(result)) stop(sprintf('there is already a column %s', name))
            result[[name]] = ez.labelcp(df[[m]][rows], df[[m]])
        }
    }
    result
}

#' count a value, or missing values, in a vector or in the rows or columns of a data frame
#' @param x a data frame or a vector. For a vector, col and dim are ignored
#' @param value the value to count, NA (default) for missing values. 5 and 5.0 are the same
#' @param col the columns to look in, evaluated by \code{\link{ez.colsel}}. NULL=all columns
#' @param dim 1=for each row, 2=for each column, 3=in total
#' @return a number for a vector or dim=3, otherwise a data frame
#' @examples
#' ez.count(c(1,NA,NA))         # 2
#' people = data.frame(sex=c("F","F","M"), height=c(69,NA,72))
#' ez.count(people)             # 1 missing value in total
#' ez.count(people, dim=1)      # missing values of each row
#' ez.count(people, 'M', dim=2)
#' @seealso \code{\link{ez.countif}}, which counts with a condition such as ".>3"
#' @export
ez.count = function(x, value=NA, col=NULL, dim=3) {
    # assume a 1d vector
    if (is.list(x) & !is.data.frame(x)) x=unlist(x,recursive=TRUE)
    # trimws trick to convert to corresponding character vector
    # https://stackoverflow.com/a/53272969/2292993
    if (is.factor(x)) x=trimws(x)
    # note: is.vector does not test if is vector as one would think
    # is.atomic(factor(1:3)) also TRUE
    if (is.atomic(x)) return(ifelse(is.na(value),sum(is.na(x)),sum(x==value,na.rm=TRUE)))

    if (!is.null(col)) x = x[ez.colsel(x,col)]
    .sum.dim(if (is.na(value)) is.na(x) else x==value, dim, na.rm=TRUE)
}

# number of TRUE for each row (dim=1), each column (dim=2), or in total (dim=3)
.sum.dim = function(m, dim, na.rm) {
    switch(dim, data.frame(count=rowSums(m,na.rm=na.rm)), data.frame(as.list(colSums(m,na.rm=na.rm)),check.names=FALSE), sum(rowSums(m,na.rm=na.rm)))
}

#' count the values that meet a condition, in a vector or in the rows or columns of a data frame
#' @param x a data frame or a vector. For a vector, col and dim are ignored
#' @param condition R code as text, in which . stands for each column, eg, '.>=3', '.=="M"', 'is.na(.)'. It must give TRUE or FALSE
#' \cr > and < do not work for factors and give NA. 5 and 5.0 are the same
#' @param col the columns to look in, evaluated by \code{\link{ez.colsel}}. NULL=all columns
#' @param dim 1=for each row, 2=for each column, 3=in total
#' @param na.rm TRUE leaves out values for which the condition is NA, FALSE makes the count NA
#' @return a number for a vector or dim=3, otherwise a data frame
#' @examples
#' ez.countif(c(1,4,5), '.>3')                # 2
#' people = data.frame(sex=c("F","F","M"), height=c(69,64,72))
#' ez.countif(people, '.>65', 'height')       # 2
#' ez.countif(people, '.=="M"', dim=2)
#' @seealso \code{\link{ez.count}}
#' @export
ez.countif = function(x, condition, col=NULL, dim=3, na.rm=FALSE) {
    # assume a 1d vector, convert to data frame for easy processing
    if (!is.data.frame(x)) {
        x=data.frame(x)
        col=NULL
        dim=3
    }
    if (!is.null(col)) x = x[ez.colsel(x,col)]

    # warning for factor > < etc, not meaningful for factors, return NA
    # na.rm=FALSE to catch NA returned above
    # condition is evaluated once per column, with . being the column
    condition = str2lang(condition)
    env = parent.frame()
    hits = suppressWarnings(data.frame(lapply(x, function(column) eval(condition, list(.=column), env)), check.names=FALSE))
    .sum.dim(hits, dim, na.rm)
}

#' add or change columns, calculated from other columns, same as \code{\link[dplyr]{mutate}}
#' @param .data a data frame
#' @param ... passed to \code{\link[dplyr]{mutate}}
#' @examples
#' ez.compute(mtcars[1:3,], kml=mpg*0.425)
#' @eval .see.dplyr()
#' @family data transformation functions
#' @export
ez.compute = function(.data, ...) dplyr::mutate(.data, ...)

#' keep the rows that meet a condition, like Select Cases in SPSS, same as \code{\link[dplyr]{filter}}
#' @param .data a data frame
#' @param ... passed to \code{\link[dplyr]{filter}}
#' @note for columns, see \code{\link[dplyr]{select}}
#' @examples
#' ez.select(mtcars, mpg>30, cyl==4)
#' @eval .see.dplyr()
#' @family data transformation functions
#' @export
ez.select = function(.data, ...) dplyr::filter(.data, ...)

#' sort the rows by columns, same as \code{\link[dplyr]{arrange}}
#' @param .data a data frame
#' @param ... passed to \code{\link[dplyr]{arrange}}
#' @examples
#' ez.sort(mtcars, cyl, dplyr::desc(mpg))
#' @eval .see.dplyr()
#' @family data transformation functions
#' @export
ez.sort = function(.data, ...) dplyr::arrange(.data, ...)

#' remove duplicated rows, but keep one of each, same as \code{\link[dplyr]{distinct}}
#' @param .data a data frame
#' @param ... passed to \code{\link[dplyr]{distinct}}
#' @note to find the duplicates or to remove all of them, see \code{\link{ez.duplicated}}
#' @examples
#' ez.unique(data.frame(a=c(1,1,2)))
#' @eval .see.dplyr()
#' @family data transformation functions
#' @export
ez.unique = function(.data, ...) dplyr::distinct(.data, ...)

#' find the rows, columns or values that occur more than once
#' @description Unlike \code{\link{duplicated}}, ez.duplicated also marks the first one of them: for c(1,1,4,5,4,6) it is TRUE for both 1 and both 4.
#' \cr ez.notduplicated is the opposite: TRUE for what occurs only once. This is not the same as unique, which keeps one of each.
#' @param x a data frame or a vector
#' @param col the columns to compare if x is a data frame, evaluated by \code{\link{ez.colsel}}. NULL=all columns
#' @param vec TRUE returns a vector, FALSE a data frame with one column 'Duplicated' (or 'NotDuplicated'), to bind to other data frames
#' @param vecgroup TRUE returns numbers instead of TRUE/FALSE: 0=not duplicated, 1=first group of duplicates, 2=second group etc
#' @param dim 1=compare rows, 2=compare columns. Ignored if x is a vector
#' @param incomparables values that never count as duplicates, eg, NA. Only for a vector, a data frame accepts only FALSE (none),
#' see https://stackoverflow.com/a/29730485/2292993
#' @param value TRUE returns the duplicated rows, columns or values themselves. vec and vecgroup are then ignored
#' @param keepall with value=TRUE and col: TRUE returns all columns of these rows, FALSE only col
#' @param ... passed to \code{\link{duplicated}}
#' @return a vector or data frame, see vec, vecgroup and value. Missing values are equal to each other, unless incomparables=NA
#' @examples
#' ez.duplicated(c(1,1,4,5,4,6))                                 # TRUE TRUE TRUE FALSE TRUE FALSE
#' ez.duplicated(c('a','b','c','b','d','a'), vecgroup=TRUE)      # 1 2 0 2 0 1
#' ez.duplicated(c(NA,NA,3), incomparables=NA)                   # FALSE FALSE FALSE
#' d = data.frame(id=c(1,2,1), age=c(20,30,40))
#' ez.duplicated(d, 'id', value=TRUE)                            # rows 1 and 3
#' ez.notduplicated(d, 'id', value=TRUE)                         # row 2
#' @seealso \code{\link{ez.unique}}
#' @export
ez.duplicated = function(x, col=NULL, vec=TRUE, vecgroup=FALSE, dim=1, incomparables=FALSE, value=FALSE, keepall=TRUE, ...){
    d = .find.duplicated(x, col, dim, incomparables, ...)
    if (value) return(.pick(if (keepall && dim==1) x else d$from, d$dup, dim))
    result = d$dup
    if (vecgroup) {
        # hack to group duplicates somehow, such that ('a','b','c','b','d','a') -> (1,2,0,2,0,1)
        text = if (is.data.frame(x) && dim==1) do.call(paste, c(unname(as.list(d$from)),sep='\r')) else vapply(d$from, function(e) paste(e,collapse='\r'), '')
        result = as.numeric(match(text, unique(text[d$dup]), nomatch=0)) * d$dup
    }
    if (vec) result else data.frame('Duplicated'=result)
}

# which rows (dim=1), columns (dim=2) or elements of a vector have a duplicate, and what was compared
.find.duplicated = function(x, col, dim, incomparables, ...) {
    if (is.data.frame(x) && !is.null(col)) x = x[ez.colsel(x,col)]
    # trick from https://stackoverflow.com/a/33552742/2292993
    # as.list() not the same as list()
    items = if (is.data.frame(x) && dim==2) as.list(x) else x
    # https://stackoverflow.com/a/7854620/2292993
    list(from=x, dup=unname(duplicated(items,incomparables=incomparables,...) | duplicated(items,fromLast=TRUE,incomparables=incomparables,...)))
}

# [ loses the labels
.pick = function(x, keep, dim) {
    if (is.data.frame(x) && dim==2) return(x[which(keep)])
    ez.labelcp(if (is.data.frame(x)) x[which(keep),,drop=FALSE] else x[which(keep)], x)
}

#' @rdname ez.duplicated
#' @export
ez.notduplicated = function(x, col=NULL, vec=TRUE, dim=1, incomparables=FALSE, value=FALSE, keepall=TRUE, ...){
    d = .find.duplicated(x, col, dim, incomparables, ...)
    if (value) return(.pick(if (keepall && dim==1) x else d$from, !d$dup, dim))
    if (vec) !d$dup else data.frame('NotDuplicated'=!d$dup)
}

#' group rows, so that the next dplyr function works within each group, like Split File in SPSS, same as \code{\link[dplyr]{group_by}}
#' @param .data a data frame
#' @param ... passed to \code{\link[dplyr]{group_by}}
#' @examples
#' dplyr::summarise(ez.split(iris, Species), mean=mean(Sepal.Length))
#' @eval .see.dplyr()
#' @family data transformation functions
#' @export
ez.split = function(.data, ...) dplyr::group_by(.data, ...)

#' add the columns of a second data frame, matched by key columns, as \code{\link[dplyr]{left_join}}, and print the sizes
#' @details Also prints the rows, columns and missing values of x, y and the result, to notice rows that were duplicated or not matched.
#' @param x a data frame, all of its rows are kept
#' @param y the data frame to join
#' @param by columns to match, NULL=all with the same name
#' @param copy passed to \code{\link[dplyr]{left_join}}
#' @param suffix added to other columns that have the same name in x and y
#' @param ... passed to \code{\link[dplyr]{left_join}}
#' @examples
#' left_join(data.frame(id=1:3, a=4:6), data.frame(id=1:2, b=7:8), by="id")
#' @eval .see.dplyr()
#' @family data transformation functions
#' @export
left_join = function(x, y, by = NULL, copy = FALSE, suffix = c(".x", ".y"), ...){
    z = dplyr::left_join(x, y, by = by, copy = copy, suffix = suffix, ...)
    ez.pprint('Recommended usage: Z = left_join(X,Y)')
    ez.pprint(sprintf('X Dim: %5d x %-5d\tNAs: %d', nrow(x), ncol(x), ez.count(x)))
    ez.pprint(sprintf('Y Dim: %5d x %-5d\tNAs: %d', nrow(y), ncol(y), ez.count(y)))
    ez.pprint(sprintf('Z Dim: %5d x %-5d\tNAs: %d', nrow(z), ncol(z), ez.count(z)))
    return(z)
}

#' delete rows with missing values, or the missing values of a vector
#' @param x a data frame or a vector. For a vector, col, n and reindex are ignored
#' @param col the columns to look in for missing values, evaluated by \code{\link{ez.colsel}}. NULL=all columns
#' @param n how many missing values a row may have to be kept: 0=none, 2=exactly 2, c(3,5)=from 3 to 5, c(-Inf,2)=up to 2
#' @param reindex TRUE numbers the rows again from 1, FALSE keeps the row names
#' @param print2scr print how many rows or values are deleted
#' @return a new data frame (invisibly) or vector
#' @examples
#' ez.dropna(c(1,NA,3))
#' d = ez.dropna(airquality)              # only complete rows
#' d = ez.dropna(airquality, 'Ozone')     # only rows with Ozone
#' d = ez.dropna(airquality, n=c(0,1))    # rows with at most one missing value
#' @seealso \code{\link{ez.colrm}} for columns with missing values
#' @export
ez.dropna = function(x, col=NULL, n=0, reindex=TRUE, print2scr=TRUE){
    if (!is.data.frame(x) && is.null(dim(x))) {
        result = if (is.factor(x)) factor(x[!is.na(x)]) else x[!is.na(x)]
        dropped = length(x)-length(result)
        if (dropped>0 & print2scr) cat(sprintf('%d NAs dropped (In: %d -> Out: %d).\n', dropped, length(x), length(result)))
        return(result)
    }

    # see https://radfordneal.wordpress.com/2008/08/20/design-flaws-in-r-2-%E2%80%94-dropped-dimensions/#comments
    # R converts a single col to a vector if the parameter col has only one col, e.g., iris[,'Sepal.Length',drop=F]
    # but iris['Sepal.Length'] will not! (iris['Sepal.Length',drop=F] actually gives a warning!)
    nas = rowSums(is.na(if (is.null(col)) x else x[ez.colsel(x,col)]))
    keep = if (length(n)==2) nas>=n[1] & nas<=n[2] else nas==n
    # slicing with [] would cause to lose attributes information, which in some case are not desired
    result = dplyr::filter(x,!!keep)
    # https://stackoverflow.com/a/7570677/2292993
    if (reindex) {row.names(result) = NULL}

    dropped = nrow(x)-nrow(result)
    if (dropped>0 & print2scr) cat(sprintf('%d rows containing NAs dropped (In: %d -> Out: %d).\n', dropped, nrow(x), nrow(result)))
    return(invisible(result))
}

#' number the rows of a data frame again from 1, eg, after rows were removed
#' @param df a data frame
#' @return a new data frame
#' @examples
#' d = iris[c(1,3),]
#' row.names(d)                # "1" "3"
#' row.names(ez.reindex(d))    # "1" "2"
#' @seealso \code{\link{ez.rownames}}
#' @export
ez.reindex = function(df){
    # https://stackoverflow.com/a/7570677/2292993
    row.names(df) = NULL
    return(df)
}

#' create an empty data frame with column names, to fill row by row with \code{\link{ez.append}}
#' @param ... the columns with their type, eg, name=character(), salary=numeric(). character(n) makes n empty rows
#' @param col a shorter way: only the column names. The columns are then of type logical, until values are added
#' @param stringsAsFactors whether text becomes a factor
#' @return a data frame without rows
#' @examples
#' results = ez.header(name=character(), mean=numeric())
#' for (name in c("mpg","wt")) {
#'     results = ez.append(results, list(name, mean(mtcars[[name]])))
#' }
#' results
#'
#' ez.header(col=c('name','mean'))
#' @seealso \code{\link{ez.append}}
#' @export
ez.header = function(..., col=NULL, stringsAsFactors=FALSE){
    if (is.null(col)) {
        return(data.frame(...,stringsAsFactors=stringsAsFactors))
    } else {
        # http://stackoverflow.com/questions/9917545/r-define-dimensions-of-empty-data-frame
        df = data.frame(matrix(NA, nrow = 0, ncol = length(col)))
        colnames(df) = col
        return(df)
    }
}

#' add one row at the end of a data frame
#' @details Slow for many rows. Often used with \code{\link{ez.header}}, see its example.
#' @param df a data frame
#' @param new.row a list with a value for each column, eg, list("Ted", 25). Not c("Ted", 25), which turns the number into text
#' @param print2scr print the new row, separated by tabs
#' @return a new data frame, the old one does not change
#' @examples
#' ez.append(data.frame(name="Al", age=30), list("Ted", 25))
#' @seealso \code{\link{ez.header}}
#' @export
ez.append = function(df, new.row, print2scr=TRUE){
    # http://vitalflux.com/learn-r-append-rows-data-frame/
    df[nrow(df)+1,] = new.row
    if (print2scr) {cat(unlist(new.row), '\n', sep='\t')}
    return(df)
}

#' reduce a vector to its one value that is not missing, and tell if there are several
#' @details To merge several rows of a person that each have only a part of the data. dplyr::coalesce does this for several vectors,
#' but does not tell about different values.
#' @param x a vector
#' @return the value. NA if all are missing. If there are different values, all of them as one text, eg, "3 | 4", and a message
#' @examples
#' ez.coalesce(c(NA,3,3))     # 3
#' ez.coalesce(c(NA,NA))      # NA
#' ez.coalesce(c(NA,3,4))     # "3 | 4", with a message
#'
#' # one row for each id. Text columns, because different values give text
#' d = data.frame(id=c(1,1,2,2), sex=c("f",NA,NA,"m"), town=c(NA,"x","y","z"))
#' dplyr::summarise(dplyr::group_by(d, id), dplyr::across(dplyr::everything(), ez.coalesce))
#' @seealso \code{\link[dplyr]{coalesce}}. See also https://stackoverflow.com/q/45515218/2292993
#' @export
ez.coalesce = function(x){
    uniVals = unique(x)
    # if contains only NA
    if (all(is.na(uniVals))) {
        return(x[NA_integer_])
    } else {
        uniVal = uniVals[!is.na(uniVals)]
        # https://stackoverflow.com/a/45201734/2292993
        if (length(uniVal)>1) {
            ez.pprint(sprintf('multiple unique values found: %s\t%s',deparse(substitute(x)),paste(x,collapse = ' | ')),color='red')
            return(paste(uniVal,collapse = ' | '))
        } else {
            return(uniVal)
        }
    }
}

#' make a data frame from vectors of different lengths, filled up with NA (Pin Pin Qi)
#' @param ... vectors with names, see example
#' @return a data frame
#' @examples
#' ez.ppq(a=1:4,b=2:4)
#' #   a  b
#' # 1 1  2
#' # 2 2  3
#' # 3 3  4
#' # 4 4 NA
#' @export
ez.ppq = function(...) {
    # https://stackoverflow.com/questions/35215027/adding-nas-to-a-vector
    result = list(...)
    # x=1:3; length(x) <- 4 will make the length of x be 4, or length(x) <- 2 will truncate
    result = data.frame(lapply(result, `length<-`, max(lengths(result))))
    return(result)
}

#' get the rows whose column has certain values, in the order of these values
#' @param df a data frame
#' @param col name of one column
#' @param values the values to look for. A value that is given twice gives its rows twice
#' @param nomatch 0=no row for a value that is not found, NA=a row with NAs
#' @param all if several rows have the same value: FALSE=only the first of them, TRUE=all, in their order
#' @param print2scr print how many rows are left out because of all=FALSE
#' @return a new data frame. The row names are the old ones, and 1.1 etc for a row that is there twice
#' @examples
#' d = data.frame(id=c(1,1,2), v=c("a","b","c"))
#' ez.match(d, "id", c(2,1))              # c, a, and a message that one row is left out
#' ez.match(d, "id", c(2,1), all=TRUE)    # c, a, b
#' @seealso \code{\link{ez.select}}
#' @export
ez.match = function(df, col, values, nomatch=0, all=FALSE, print2scr=TRUE) {
    .check.col(df,col)
    # https://stackoverflow.com/a/11977256/2292993
    rows = match(values, df[[col]], nomatch=nomatch)
    if (all) {
        # for each row, the first value that it has, and for each value its rows
        found = unique(values); first = match(df[[col]], found)
        groups = split(seq_along(first), factor(first, seq_along(found)))
        rows = unlist(Map(function(row, group) if (row %in% c(0,NA)) row else groups[[group]], rows, match(values, found)), use.names=FALSE)
    } else {
        left.out = sum(df[[col]] %in% values) - length(unique(rows[!rows %in% c(0,NA)]))
        if (print2scr && left.out>0) ez.pprint(sprintf('%d more rows have one of these values. all=TRUE gives all rows', left.out))
    }
    # selecting rows loses the labels
    ez.labelcp(df[rows,,drop=FALSE], df)
}
