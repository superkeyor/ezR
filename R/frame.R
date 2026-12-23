# data frames: columns, rows, reshaping, duplicates, attributes

#' alias of data.frame
#' @param ... passed to \code{\link{data.frame}}
#' @examples
#' sx = c("F", "F", "F", "M", "M", "M")
#' ht = c(69, 64, 67, 68, 72, 71)
#' wt = c(148, 132, 142, 149, 167, 165)
#' people = data.frame(sx, ht, wt)
#' @export
ez.frame = function(...) data.frame(...)

#' generate a predefine data frame for testing, debugging, playing and etc
#' @description Generate a predefine frame for testing, debugging, playing and etc
#' @export
ez.play = function() {
    out = data.frame(AStrFac=c("hello","info","info","victory"),BStr=c("world","map","win","map"),FNum=c(3.400, -43.000, 0.123, -1.320),INum=c(9, 0, 2351, 101),Mix=c(NA,'ad',NA,329),Yam=c(19821123, 19821123, 30.102, NA),stringsAsFactors=TRUE)
    rownames(out)=c('a','b','c','d')
    out[['BStr']] = as.character(out[['BStr']])
    out
}

#' alias of \code{\link[data.table]{transpose}}
#' @param x a data frame or a list
#' @param ... passed to \code{\link[data.table]{transpose}}
#' @export
ez.transpose = function(x, ...) data.table::transpose(x, ...)

#' length of an object
#' @param x a vector or a data frame
#' @return if a character vector with only one element, returns the number of characters in that item
#' \cr if a character vector with more than one element, returns the number of elements
#' \cr data frame, returns the number of rows
#' \cr NA returns 0
#' \cr everything else, call length()
#' @examples
#' # x <- c("Hello", "world!")
#' # > length(x)
#' # [1] 2
#' # > nchar(x)
#' # [1] 5 6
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

#' size of an object
#' @param x data.frame
#' @param dim 1=row, 2=col, 3=both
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

#' all row names, alias of \code{\link{row.names}}, there are also names(), colnames(), rownames(), row.names() but no col.names()
#' @param df a data frame
#' @seealso \code{\link{nrow}}, \code{\link{ncol}}, \code{\link{dim}}, \code{\link{length}}
#' \cr \code{\link{ez.len}}, \code{\link{ez.size}}
#' \cr \code{\link{names}}, \code{\link{colnames}}, \code{\link{rownames}}, \code{\link{row.names}},
#' \cr \code{\link{ez.rnames}}, \code{\link{ez.cnames}}, \code{\link{ez.names}} \code{\link{ez.reindex}}
#' @export
ez.rnames = function(df) row.names(df)

#' all column names, alias of \code{\link{names}}, there are also names(), colnames(), rownames(), row.names() but no col.names()
#' @param df a data frame
#' @param ... passed to \code{\link{colnames}}
#' @seealso \code{\link{nrow}}, \code{\link{ncol}}, \code{\link{dim}}, \code{\link{length}}
#' \cr \code{\link{ez.len}}, \code{\link{ez.size}}
#' \cr \code{\link{names}}, \code{\link{colnames}}, \code{\link{rownames}}, \code{\link{row.names}},
#' \cr \code{\link{ez.rnames}}, \code{\link{ez.cnames}}, \code{\link{ez.names}}
#' @export
ez.cnames = function(df, ...) colnames(df, ...)

#' all column names, alias of \code{\link{names}}, there are also names(), colnames(), rownames(), row.names() but no col.names()
#' @param df a data frame
#' @param ... passed to \code{\link{colnames}}
#' @seealso \code{\link{nrow}}, \code{\link{ncol}}, \code{\link{dim}}, \code{\link{length}}
#' \cr \code{\link{ez.len}}, \code{\link{ez.size}}
#' \cr \code{\link{names}}, \code{\link{colnames}}, \code{\link{rownames}}, \code{\link{row.names}},
#' \cr \code{\link{ez.rnames}}, \code{\link{ez.cnames}}, \code{\link{ez.names}}
#' @export
ez.names = function(df, ...) colnames(df, ...)

#' reconstruct to long format, wrapper of \code{\link[stats]{reshape}}
#' @description can handle one (similar to gather(), which does not require index input) or two repetitions
#' @param df a data frame
#' @param id unique identification variable, or variable combination
#' @param indexname variable name (column to be created) for timing/repetition/index variable, such as "session"
#' @param index level name (value labels to be created) for each timing/repetition/index point, such as c("1,2"), c("Pre, Post")
#' @param measurename variable name (column/columns to be created) for the measurement, such as "BDI"
#' @param measure column names (existing) that are the repeated measures, such as c("BDI_Pre","BDI_Post")
#' @param drop variables to drop before reshaping
#' @param ... passed to \code{\link[stats]{reshape}}
#' @return a new df, label attributes seem to be intact.
#' @note refer to my spss syntax 'Time(2) | Measure1(Pre1 Post1) | Measure2(Pre2 Post2) +/- Subject'
#' \cr if index=c("Pre","Post"), then the character would not be viewed by ez.vx; index=1:2 will be int and fine.
#' @examples
#' df <- data.frame(
#'     id = 1:10,
#'     time = as.Date('2009-01-01') + 0:9,
#'     Q3.2.1. = rnorm(10, 0, 1),
#'     Q3.2.2. = rnorm(10, 0, 1),
#'     Q3.2.3. = rnorm(10, 0, 1),
#'     Q3.3.1. = rnorm(10, 0, 1),
#'     Q3.3.2. = rnorm(10, 0, 1),
#'     Q3.3.3. = rnorm(10, 0, 1)
#' )
#' ez.2long(df, "id",
#'        "loop_number",c(1:3),
#'        c('Q3.2','Q3.3'),
#'        list(c("Q3.2.1.","Q3.2.2.","Q3.2.3."),c("Q3.3.1.","Q3.3.2.","Q3.3.3.")))
#' @eval .see.dplyr()
#' @family data transformation functions
#' @export
ez.2long = function(df, id, indexname, index, measurename=NULL, measure=NULL, drop=NULL, ...){
    # 'Time(2) | Measure1(Pre1 Post1) | Measure2(Pre2 Post2) +/- Subject'
    # timevar: variable name for timing/repetition variable, such as "session"
    # times: level name for each timing/repetition point, such as c("1,2"), c("Pre, Post")
    # v.names: variable name for the measurement, such as "BDI"
    # varying: column names that are the repeated measures, such as c("BDI_Pre","BDI_Post")
    # drop: variables to drop before reshaping
    # sep: separator in the variable names

    # re-assure df is a data frame, rather than tbl or data.table types, which reshape would not work well
    df = data.frame(df)
    result = stats::reshape(df, idvar=id,
                            timevar=indexname, times=index,
                            v.names=measurename,varying=measure,
                            direction="long",
                            drop=drop,
                            sep="_", ...)
    row.names(result) = NULL
    return(result)
}

#' reconstruct to wide format, wrapper of \code{\link[stats]{reshape}}
#' @param df a data frame
#' @param id unique identification variable, or variable combination
#' @param indexname variable name for timing/repetition/index variable, such as "session"
#' @param measure column names that are the repeated measures, such as c("BDI_Pre","BDI_Post")
#' @param drop variables to drop before reshaping
#' @param sep could be '_acc_'
#' @param ... passed to \code{\link[stats]{reshape}}
#' @return a new df. Because of the structural change, lable attributes would be lost and can NOT be copied with \code{\link[sjlabelled]{copy_labels}}--not a subset.
#' @note refer to my spss syntax 'SUBJID * Time [School] - Measure2'
#' @examples
#' set.seed(10)
#' df <- data_frame(
#'     Person = rep(c("greg", "sally", "sue"), each=2),
#'     Time = rep(c("Pre", "Post"), 3),
#'     Score1 = round(rnorm(6, mean = 80, sd=4), 0),
#'     Score2 = round(jitter(Score1, 15), 0),
#'     Score3 = 5 + (Score1 + Score2)/2
#' )
#' df = data.frame(df)
#' ez.2wide(df,
#'         "Person",
#'         "Time",
#'         c("Score1","Score2","Score3"))
#' @eval .see.dplyr()
#' @family data transformation functions
#' @export
ez.2wide = function(df, id, indexname, measure=NULL, drop=NULL, sep='_', ...){
    # 'SUBJID * Time [School] - Measure2'
    # note: v.names not varying
    df = data.frame(df)
    result = stats::reshape(df,
                            idvar=id,
                            timevar=indexname,
                            v.names=measure,
                            direction="wide",
                            drop=drop,
                            sep=sep, ...)
    row.names(result) = NULL
    return(result)
}

#' count the occurrence of a single value in data frame columnwise, or rowwise, or both
#' @description count within one or more than one columns/rows, or entire data frame (ie, all columns/rows)
#' @param x data frame or vector, if vector, parameters col, dim are ignored
#' @param value value to be counted, could be NA. Note, may not differentiate 5.0 and 5, ie. 5.0==5 TRUE
#' @param col column evaluated by eval('dplyr::select()'), single or vector. If NULL, all columns used
#' @param dim 1=along row (rowwise), 2=along col (colwse), 3=area, both, grand total (within specified cols/rows)
#' @return a data frame, if dim=1/2; a single value if dim=3.
#' \cr vector input x always outputs a single value.
#' @examples
#' sx = c("F", "F", "F", "M", "M", "M")
#' ht = c(69, 64, 67, 68, 72, 71)
#' wt = c(148, 132, 142, 149, 167, 165)
#' people = data.frame(sx, ht, wt)
#' ez.count(people,'M',dim=2)
#' @seealso \code{\link{ez.countif}}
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

    if (!is.null(col)) x = x[ez.selcol(x,col)]
    .sum.dim(if (is.na(value)) is.na(x) else x==value, dim, na.rm=TRUE)
}

# number of TRUE for each row (dim=1), each column (dim=2), or in total (dim=3)
.sum.dim = function(m, dim, na.rm) {
    switch(dim, data.frame(count=rowSums(m,na.rm=na.rm)), data.frame(as.list(colSums(m,na.rm=na.rm))), sum(rowSums(m,na.rm=na.rm)))
}

#' conditionally count the occurrence of a single value in data frame columnwise, or rowwise, or both
#' @description count within one or more than one columns/rows, or entire data frame (ie, all columns/rows)
#' @param x data frame or vector, if vector, parameters col, dim are ignored
#' @param condition a string like '.>=3', '.=="M"', 'is.na(.)', 'ifelse()'
#' \cr must use . to refer to each column of data frame (vectorized)
#' \cr must be able to be evaluated as TRUE/FALSE (essentially sum up TRUE)
#' \cr wrapper of mutate_all(funs(condition)), so the same syntax
#' \cr Note, may not differentiate 5.0 and 5, ie. 5.0==5 TRUE
#' \cr > < etc, not meaningful for factors, return NA
#' \cr na.rm=FALSE to catch NA returned above
#' @param col column evaluated by eval('dplyr::select()'), single or vector. If NULL, all columns used
#' @param dim 1=along row (rowwise), 2=along col (colwse), 3=area, both, grand total (within specified cols/rows)
#' @param na.rm leave out NA in the evaluated condition, otherwise a count with NA is NA
#' @return a data frame, if dim=1/2; a single value if dim=3.
#' \cr vector input x always outputs a single value.
#' @examples
#' sx = c("F", "F", "F", "M", "M", "M")
#' ht = c(69, 64, 67, 68, 72, 71)
#' wt = c(148, 132, 142, 149, 167, 165)
#' people = data.frame(sx, ht, wt)
#' ez.countif(people,'.=="M"','wt', dim=2)  # wt 0
#' ez.countif(people,'.>150', dim=2)   # sx ht wt   NA  0  2
#' ez.countif(people$wt, '.==165')
#' @seealso \code{\link{ez.countif}}
#' @export
ez.countif = function(x, condition, col=NULL, dim=3, na.rm=FALSE) {
    # assume a 1d vector, convert to data frame for easy processing
    if (!is.data.frame(x)) {
        x=data.frame(x)
        col=NULL
        dim=3
    }
    if (!is.null(col)) x = x[ez.selcol(x,col)]

    # warning for factor > < etc, not meaningful for factors, return NA
    # na.rm=FALSE to catch NA returned above
    # condition is evaluated once per column, with . being the column
    condition = str2lang(condition)
    env = parent.frame()
    hits = suppressWarnings(data.frame(lapply(x, function(column) eval(condition, list(.=column), env)), check.names=FALSE))
    .sum.dim(hits, dim, na.rm)
}

#' reorder all cols, or sort all cols alphabetically
#' @param df a data frame
#' @param new.order c('','',''), number of cols must match that of all cols (when para col=NULL) or specified by para col.
#' or, new.order='az' or 'za', sort all cols alphabetically
#' @param col NULL=all columns, otherwise restricted to specified cols, eg, ( internally evaluated by eval('dplyr::select()') )
#' \cr 'c(sample_num,mother_num)' (quoted) or c("sample_num","mother_num") (not quoted)
#' \cr 1:4 (not quoted)
#' \cr 'col1:col3' (quoted)
#' \cr '-(ABCB1_c1236t:pgp_rs2032582)', '-c(neonate_admit_NICU,BDNF)' (quoted)
#' @return a new df, old one does not change
#' @eval .see.dplyr()
#' @family data transformation functions
#' @export
ez.recols = function(df,new.order,col=NULL){
    # http://rrubyperlundich.blogspot.com/2011/06/r-sorting-vectors-sort-vs-order.html
    # the result of sort() is a vector consisting of elements of the original (unsorted) vector
    # order(), we get a vector with the ordered indices of the original (unsorted) vector
    if (is.null(col)) {
        # use all(), because new.order might be a vector
        # na.last=FALSE, makes na appears first, here it does not matter, because col names should not be NA
        if(all(new.order=='az')) new.order=order(colnames(df), na.last = FALSE, decreasing = FALSE)
        if(all(new.order=='za')) new.order=order(colnames(df), na.last = FALSE, decreasing = TRUE)
        if (length(new.order)!=length(colnames(df))) stop('new col names length mismatches old one')
    } else {
        names_all = colnames(df)
        names_sel = (ez.selcol(df,col))
        selected = is.element(names_all,names_sel)
        names_not_sel = names_all[!selected]

        if(all(new.order=='az')) new.order=sort(names_sel, na.last = FALSE, decreasing = FALSE)
        if(all(new.order=='za')) new.order=sort(names_sel, na.last = FALSE, decreasing = TRUE)
        if (length(new.order)!=length(names_sel)) stop('new col names length mismatches old one')
        new.order = c(names_not_sel,new.order)
    }
    return(df[new.order])
}

#' reorder a single col (sort of, see below)
#' @param df a data frame
#' @param movecommand sth like "v17, v18 before v3; v6, v16 last; v5 first", supports before/after, last/first. Multiple variables could be spearated by "," "space" or ", space" (spaces=sapce).
#' @eval .see.dplyr()
#' @family data transformation functions
#' @export
ez.recol = function(df, movecommand) {
    # modified from http://stackoverflow.com/questions/12544888/
    invec = names(df)
    movecommand = lapply(strsplit(strsplit(movecommand, ";")[[1]], ",|\\s+"),
                          function(x) x[x != ""])
    movelist = lapply(movecommand, function(x) {
        Where = x[which(x %in% c("before", "after", "first", "last")):length(x)]
        ToMove = setdiff(x, Where)
        list(ToMove, Where)
    })
    myVec = invec
    for (i in seq_along(movelist)) {
        temp = setdiff(myVec, movelist[[i]][[1]])
        A = movelist[[i]][[2]][1]
        if (A %in% c("before", "after")) {
            ba = movelist[[i]][[2]][2]
            if (A == "before") {
                after = match(ba, temp)-1
            } else if (A == "after") {
                after = match(ba, temp)
            }
        } else if (A == "first") {
            after = 0
        } else if (A == "last") {
            after = length(myVec)
        }
        myVec = append(temp, values = movelist[[i]][[1]], after = after)
    }
    df[myVec]
}

#' @rdname ez.recol
#' @export
ez.move = ez.recol

#' rename all cols, see also \code{\link{ez.rncol}}
#' @param df a data frame
#' @param new.names c('','',''), number of cols must match
#' @return a new df, old one does not change
#' @eval .see.dplyr()
#' @family data transformation functions
#' @export
ez.rncols = function(df,new.names){
    if (length(colnames(df))!=length(new.names)) stop('col length not match')
    names(df) = new.names
    return(df)
}

#' convert all column names to lower case
#' @param df a data frame
#' @return a new df, old one does not change
#' @eval .see.dplyr()
#' @family data transformation functions
#' @export
ez.2lower = function(df){
    result = df
    names(result) = tolower(names(result))
    return(result)
}

#' rename a single or many col, see also \code{\link{ez.rncols}}
#' @description alias of \code{\link[reshape]{rename}} \code{\link{ez.rename}}
#' @param df a data frame
#' @param replace c("oldColName"="newColName") or c(oldColName="newColName"), c(wt = "weight", cyl = "cylinders")
#' @return a new df, old one does not change
#' @eval .see.dplyr()
#' @family data transformation functions
#' @export
ez.rncol = function (df, replace) {
    # reshape::rename
    replacement = replace[names(df)]
    names(df)[!is.na(replacement)] = replacement[!is.na(replacement)]
    df
}

#' rename a single or many col
#' @description alias of \code{\link[reshape]{rename}} \code{\link{ez.rncol}}
#' @param df a data frame
#' @param replace c("oldColName"="newColName") or c(oldColName="newColName"), c(wt = "weight", cyl = "cylinders")
#' @return a new df, old one does not change
#' @eval .see.dplyr()
#' @family data transformation functions
#' @export
ez.rename = function(df, replace) ez.rncol(df, replace)

#' create a new col, may use \code{\link[dplyr]{mutate}} instead
#' @param df a data frame
#' @param new.name ''
#' @param value NA (default)
#' @return a new df, old one does not change
#' @eval .see.dplyr()
#' @family data transformation functions
#' @export
ez.newcol = function(df, new.name, value=NA){
    df[new.name] = value
    return(df)
}

#' alias of \code{\link[dplyr]{mutate}}
#' @param .data a data frame
#' @param ... passed to \code{\link[dplyr]{mutate}}
#' @eval .see.dplyr()
#' @family data transformation functions
#' @export
ez.compute = function(.data, ...) dplyr::mutate(.data, ...)

#' alias of \code{\link[dplyr]{filter}}
#' @param .data a data frame
#' @param ... passed to \code{\link[dplyr]{filter}}
#' @eval .see.dplyr()
#' @family data transformation functions
#' @export
ez.select = function(.data, ...) dplyr::filter(.data, ...)

#' alias of \code{\link[dplyr]{arrange}}
#' @param .data a data frame
#' @param ... passed to \code{\link[dplyr]{arrange}}
#' @eval .see.dplyr()
#' @family data transformation functions
#' @export
ez.sort = function(.data, ...) dplyr::arrange(.data, ...)

#' alias of \code{\link[dplyr]{distinct}}
#' @param .data a data frame
#' @param ... passed to \code{\link[dplyr]{distinct}}
#' @eval .see.dplyr()
#' @family data transformation functions
#' @export
ez.unique = function(.data, ...) dplyr::distinct(.data, ...)

#' duplicated
#' @description find the duplicated rows/cols in a data frame or duplicated elements in a vector of any data type (factor, char, numeric)
#' \cr ez.notduplicated is not the same as unique, but unique/distinct minus any of the duplicated
#' @param x a data frame or a vector/col of any data type (factor, char, numeric)
#' @param col restrict to the columns where you would like to search for duplicates, evaluated by eval('dplyr::select()'); e.g., 3, c(3), 2:5, "place", c("place","age")
#' \cr if x is a data frame, col is specified (e.g., "cond"), check that col only
#' \cr if x is a data frame, col is unspecified (i.e., NULL default), check all cols in x
#' \cr if x is not a data frame, col is ignored
#' @param vec TRUE/FALSE, if TRUE, returns a vector of TRUE/FALSE indicating duplicates;
#' \cr if FALSE, returns a df with one column 'Duplicated' of TRUE/FALSE
#' \cr This is useful for binding with other data frames
#' \cr T/F could be replaced by 0,1,2, see vecgroup
#' @param vecgroup TRUE/FALSE, if TRUE, returns a vector of 0,1,2 indicating duplicates, where
#' \cr 0=F, no duplicates; 1=duplicates group 1; 2=duplicates group 2, etc
#' @param dim 1=find duplicated rows, 2=find duplicated cols. dim has no effect when x is a vector
#' @param incomparables a vector of values that cannot be compared. FALSE is a special value, meaning that all values can be compared,
#' \cr and may be the only value accepted for methods other than the default. It will be coerced internally to the same type as x.
#' \cr not applicable to data.frame x (see https://stackoverflow.com/a/29730485/2292993), but ok for vector x
#' @param value TRUE/FALSE, if TRUE, returns actual duplicated values, instead of logicals.
#' The returned data type is the same as the original (data frame->data frame, factor->factor, etc, because only slicing based on logicals).
#' Ignore/Overwrite vec, vecgroup.
#' @param keepall TRUE/FALSE, only applicable when value=T (otherwise ignored). When col is specified, value only returns for that col. Use keepall=T to return all cols in input df
#' @param ... passed to \code{\link{duplicated}}
#' @return depends, see vec above (By default, missing values are regarded as equal, to avoid that, pass incomparables=NA)
#' \cr this is different from the built-in R \code{\link{duplicated}}
#' \cr x <- c(1, 1, 4, 5, 4, 6)  duplicated(x) returns [1] FALSE TRUE FALSE FALSE TRUE FALSE
#' \cr but ez.duplicated(x) returns [1] TRUE TRUE TRUE FALSE TRUE FALSE
#' \cr Also, the function has a trick, so that duplicated cols could be checked, while the native duplicated cannot directly apply to cols. See https://stackoverflow.com/questions/9818125/
#' @examples
#' c(2,2,3) %>% data.frame(col=.) %>% ez.duplicated(incomparables = 4)  # error
#' c(2,2,3) %>% ez.duplicated(incomparables = 4)  # OK  note that 4 is not even an element of the vector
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
    if (is.data.frame(x) && !is.null(col)) x = x[ez.selcol(x,col)]
    # trick from https://stackoverflow.com/a/33552742/2292993
    # as.list() not the same as list()
    items = if (is.data.frame(x) && dim==2) as.list(x) else x
    # https://stackoverflow.com/a/7854620/2292993
    list(from=x, dup=unname(duplicated(items,incomparables=incomparables,...) | duplicated(items,fromLast=TRUE,incomparables=incomparables,...)))
}

.pick = function(x, keep, dim) if (is.data.frame(x) && dim==1) x[which(keep),,drop=FALSE] else x[which(keep)]

#' @rdname ez.duplicated
#' @export
ez.notduplicated = function(x, col=NULL, vec=TRUE, dim=1, incomparables=FALSE, value=FALSE, keepall=TRUE, ...){
    d = .find.duplicated(x, col, dim, incomparables, ...)
    if (value) return(.pick(if (keepall && dim==1) x else d$from, !d$dup, dim))
    if (vec) !d$dup else data.frame('NotDuplicated'=!d$dup)
}

#' alias of \code{\link[dplyr]{group_by}}
#' @param .data a data frame
#' @param ... passed to \code{\link[dplyr]{group_by}}
#' @eval .see.dplyr()
#' @family data transformation functions
#' @export
ez.split = function(.data, ...) dplyr::group_by(.data, ...)

#' alias of \code{\link[dplyr]{left_join}} with a bit additional summary printout
#' @param x a data frame
#' @param y the data frame to join
#' @param by columns to match, NULL=all with the same name
#' @param copy passed to \code{\link[dplyr]{left_join}}
#' @param suffix added to columns with the same name
#' @param ... passed to \code{\link[dplyr]{left_join}}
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

#' delete/remove one or many cols, may use \code{\link[dplyr]{select}} instead, alias of \code{\link{ez.delete}} \code{\link{ez.rmcol}} \code{\link{ez.rmcols}}
#' @param df a data frame
#' @param col evaluated by eval('dplyr::select()'), sth like 'Month' or c('Month','Day'). If not existing in df, nothing happens. Special situations: If NULL, auto delete/remove cols that are all empty or NAs. If a single decimal number less than 1 (NOT 1), any column whose non-missing rate less than the specified number will be removed (eg, col=0.85, keep >=0.85; or col=0.9999, remove <0.9999, essentially keep only completed cols)
#' @param print2scr print what is done
#' @return a new df, old one does not change
#' @eval .see.dplyr()
#' @family data transformation functions
#' @export
ez.del = function(df,col=NULL,print2scr=TRUE){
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
        col = tryCatch(ez.selcol(df,col), error=function(e) col)
        gone = col[col %in% colnames(df)]
        text = 'columns deleted'
    }
    if (length(gone)>0) {
        if (print2scr) cat(sprintf('%s\n\n%d %s\n', toString(gone), length(gone), text))
        df[gone] = NULL
    }
    return(df)
}

#' @rdname ez.del
#' @export
ez.delete = ez.del

#' @rdname ez.del
#' @export
ez.rmcols = ez.del

#' @rdname ez.del
#' @export
ez.rmcol = ez.del

#' keep rows that have a certain number (range) of NAs anywhere/somewhere and delete others
#' @description could also accept a vector/factor as input, if so, then col,n,reindex ignored (factor->char->factor)
#' @param x a data frame, or a vector
#' @param col internally evaluated by eval('dplyr::select()'), restrict to the columns where you would like to search for NA; eg, 3, c(3), 2:5, "place", c("place","age")
#' \cr default is NULL, search for all columns.
#' @param n integer or vector, 0, c(3,5), number/range of NAs allowed.
#' \cr If a number, the exact number of NAs kept
#' \cr Range includes both ends 3<=n<=5
#' \cr Range could be -Inf, Inf
#' @param reindex whether to keep original row index or reindex
#' \cr eg, original row.names() is 1, 2, 3, then drop row 2
#' \cr if not reindex, new index is 1, 3
#' \cr if reindex, new index is 1, 2
#' @param print2scr T/F. if T, print out rows containing NAs dropped (In: -> Out: )
#' @return a new df with rows that have NA(s) removed, or a new vector/factor without NAs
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
    nas = rowSums(is.na(if (is.null(col)) x else x[ez.selcol(x,col)]))
    keep = if (length(n)==2) nas>=n[1] & nas<=n[2] else nas==n
    # slicing with [] would cause to lose attributes information, which in some case are not desired
    result = dplyr::filter(x,!!keep)
    # https://stackoverflow.com/a/7570677/2292993
    if (reindex) {row.names(result) = NULL}

    dropped = nrow(x)-nrow(result)
    if (dropped>0 & print2scr) cat(sprintf('%d rows containing NAs dropped (In: %d -> Out: %d).\n', dropped, nrow(x), nrow(result)))
    return(invisible(result))
}

#' reset the index of a data frame from 1...N
#' @description internally call row.names(df) <- NULL
#' @param df a data frame
#' @return a new df
#' @examples
#' # occasionally, the index of a data frame could be broken, eg, after removing a row:
#' # original row.names() is 1, 2, 3, then drop row 2
#' # if not reindex, new index is 1, 3
#' # if reindex, new index is 1, 2
#' @seealso \code{\link{ez.rnames}}
#' @export
ez.reindex = function(df){
    # https://stackoverflow.com/a/7570677/2292993
    row.names(df) = NULL
    return(df)
}

#' create a header for a data frame; also create the data frame
#' @description wrapper of data.frame(), commonly use together with \code{\link{ez.append}}
#' @param ... e.g., col1=character(n), 'col2'=numeric(n) where n defaults to 0, represents n of rows in the data frame, '' around col name is optional
#' @param col optional (default=NULL), specify only if massively assign col names (i.e. header), see example
#' @param stringsAsFactors defaults to FALSE (data.frame() defaults to TRUE)
#' @return an (empty) df with specified col names
#' @examples
#' postdoc=ez.header(name=character(),'salary'=numeric())
#' postdoc=ez.header(col=c('name','salary'))  # <--note that 'name','salary' data type is logical in this usage
#'
#' # typical use:
#' results = ez.header(variable=character(),class=character(),n=numeric())
#' vars=colnames(x)
#' for (var in vars) {
#'     var=
#'     cls=
#'     n=
#'     results = ez.append(results,list(var,cls,n))
#' }
#' ez.savex(results,'x.xlsx')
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

#' append a row to an exisiting data frame
#' @description could be slow, commonly use together with \code{\link{ez.header}}
#' @param df df to be appended
#' @param new.row a list, e.g.,  list("Ted", 25)  <-- use list can preserve element data type
#' @param print2scr whether to print the new row to string (auto separated by tab), default TRUE
#' @return a new df, old passed df does not change
#' @note although passing in new.row as a vector is fine, c(char,numeric) converts everything to char, bit when saving in excel, num formated as text
#' @examples
#' # typical use:
#' results = ez.header(variable=character(),class=character(),n=numeric())
#' vars=colnames(x)
#' for (var in vars) {
#'     var=
#'     cls=
#'     n=
#'     results = ez.append(results,list(var,cls,n))
#' }
#' ez.savex(results,'x.xlsx')
#' @seealso \code{\link{ez.header}}
#' @export
ez.append = function(df, new.row, print2scr=TRUE){
    # http://vitalflux.com/learn-r-append-rows-data-frame/
    df[nrow(df)+1,] = new.row
    if (print2scr) {cat(unlist(new.row), '\n', sep='\t')}
    return(df)
}

#' coalesce values in a vector
#' @description see example for more details, dplyr::coalesce do columnwise, only replace NA, but do not detect conflicts if not NA
#' @param x a single vector, c(NA,3,3), c(NA,3,4), c(NA,NA)
#' @return depends, see example
#' @examples
#' ez.coalesce(c(NA,3,3))  # 3
#' ez.coalesce(c(NA,NA))  # NA
#' ez.coalesce(c(NA,3,4))  # c(3,4)
#'
#' # typical use for coalesce by rows, see https://stackoverflow.com/q/45515218/2292993
#' df <- data.frame(A=c(1,1,2,2,2),B=c(NA,2,NA,4,4),
#'                  C=c(3,NA,NA,5,NA),D=c(NA,2,3,NA,NA),E=c(5,NA,NA,4,4))
#' df %>% group_by(A) %>% summarise_all(funs( ez.coalesce(.) ))
#'
#' df <- data.frame(A=c(1,1,2,2,2),B=c(NA,2,NA,4,5),
#'                  C=c(3,NA,NA,5,NA),D=c(NA,2,3,NA,NA),E=c(5,NA,NA,4,4))
#' df %>% group_by(A) %>% summarise_all(funs( ez.coalesce(.) ))
#' # ->default give summarise_all an error, but I hack to give '4 | 5' as a string
#' # print/show all values, store all unique values
#' @seealso \code{\link[dplyr]{coalesce}}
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

#' ppq
#' @description Pin Pin Qi, input (named) vectors of different length and output a data frame with NA appended to the same length
#' @param ... internal for list(...), see example
#' @return a data frame
#' @examples
#' ez.ppq(a=1:4,b=2:4)
#' # a  b
#' # 1  2
#' # 2  3
#' # 3  4
#' # 4 NA
#' @export
ez.ppq = function(...) {
    # https://stackoverflow.com/questions/35215027/adding-nas-to-a-vector
    result = list(...)
    # x=1:3; length(x) <- 4 will make the length of x be 4, or length(x) <- 2 will truncate
    result = data.frame(lapply(result, `length<-`, max(lengths(result))))
    return(result)
}

#' select col names in a df
#' @description select col names in a df, evaluated by sprintf('dplyr::select(df,%s, ...)',toString(col)
#' @param df df
#' @param col a string or a vector or NULL (NULL=all cols)
#' \cr recommended usage:
#' \cr c("sample_num","mother_num") (not quoted)
#' \cr 1:4 (not quoted), c(2,1,3) --> the returned order will be 2,1,3 (not in original df col order)
#' \cr 'col1:col3', 'col3:col5, col7:col8', (quoted)
#' \cr '-(ABCB1_c1236t:pgp_rs2032582)', '-c(neonate_admit_NICU,BDNF)' (quoted)
#' \cr
#' \cr OK usage:
#' \cr 'c(sample_num,mother_num)', 'sample_num,mother_num', '1, col3:col5, col7:col8'
#' @param ... not used
#' @return vector of col names (if no col matched, resturn NULL, for easy later use with c(NULL,'a col') -> c('a col'))
#' @examples
#' # regular expression should use four slashes \\\\
#' 'matches("cci[i]?\\\\d\\\\d$")'
#' @export
ez.selcol = function(df,col=NULL, ...) {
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

#' sanitize col names
#' @description replace certain characters (all occurrence) in all column names, using regular expression and gsub(). see also \code{\link{ez.clcoldata}}
#' @param df df
#' @param pattern search
#' @param replacement replacement
#' @param fixed FALSE=regex mode on, TRUE=regex mode off
#' @param ignore.case if FALSE, the pattern matching is case sensitive and if TRUE, case is ignored during matching.
#' @param perl Perl-compatible regexps be used, without perl, [[:space:][:punct:]] works, but not [\\s[:punct:]]
#' so seems always a good idea to turn on perl compatible. see \code{\link{gsub}}.
#' ignored when fixed=TRUE
#' @param col NULL=all columns, otherwise restricted to specified cols, eg, ( internally evaluated by eval('dplyr::select()') )
#' \cr 'c(sample_num,mother_num)' (quoted) or c("sample_num","mother_num") (not quoted)
#' \cr 1:4 (not quoted)
#' \cr 'col1:col3' (quoted)
#' \cr '-(ABCB1_c1236t:pgp_rs2032582)', '-c(neonate_admit_NICU,BDNF)' (quoted)
#' @return a new df with column names cleaned, old df does not change
#' @examples
#' # all upper to lower using regex (ignore.case=FALSE or TRUE does not matter)
#' ez.clcolnames(iris,pattern='([[:upper:]])', replacement = '\\L\\1', perl = TRUE, ignore.case=FALSE)
#' @seealso see also \code{\link{ez.clcoldata}}
#' @export
ez.clcolnames = function(df,pattern='[[:space:][:punct:]]',replacement='.',fixed=FALSE,ignore.case=FALSE,perl=TRUE,col=NULL) {
    # ignore perl when fixed is true, otherwise issuing a warning
    if (fixed) perl=FALSE
    if (is.null(col)){
        colnames(df) = gsub(pattern, replacement, colnames(df), fixed=fixed, ignore.case=ignore.case, perl=perl)
        # R cannot have var starting with _
        colnames(df) = gsub('^_', 'X_', colnames(df), fixed=FALSE, perl=TRUE)
    } else {
        names_all = colnames(df)
        names_sel = (ez.selcol(df,col))
        selected = is.element(names_all,names_sel)
        names_new = dplyr::if_else(selected,gsub(pattern, replacement, names_all, fixed=fixed, ignore.case=ignore.case, perl=perl),names_all)
        colnames(df) = names_new
        colnames(df) = gsub('^_', 'X_', colnames(df), fixed=FALSE, perl=TRUE)
    }
    return(df)
}

#' sanitize column-wise char data
#' @description sanitize column-wise char data (if not numeric,logical,date), see also \code{\link{ez.clcolnames}}
#' @param x a data frame or a vector
#' @param col evaluated by \code{\link{ez.selcol}}(x,col). Or, NULL=all cols.
#' @param procedures c('toupper','removeleading0') or 'tolower'
#' @return a new data frame or vector
#' @seealso \code{\link{ez.clcolnames}}
#' @export
ez.clcoldata = function(x, col=NULL, procedures=c('toupper','removeleading0')) {
    .each.col(x, col, function(e) {
        if (is.numeric(e) || is.logical(e) || ez.is.date(e)) return(e)
        factored = is.factor(e)
        if (factored) {e=as.character(e)}

        if ('toupper' %in% procedures) e = toupper(e)
        if ('tolower' %in% procedures) e = tolower(e)
        if ('removeleading0' %in% procedures) e = sub('^0+(?=.)','',e,perl=TRUE)  # not the only 0

        if (factored) {e=as.factor(e)}
        tryCatch(ez.labels.set(e,""), error=function(err) e, warning = function(w) e)
    })
}

#' remove specified attributes
#' @param x a data frame or a vector
#' @param col evaluated by \code{\link{ez.selcol}}(x,col). Or, NULL=all cols.
#' @param attrs variable label: c('variable.labels', 'label'); value labels: c('value.labels', 'labels'). run names(attributes(x)) to see all attributes
#' @param ... not used
#' @return a new data frame or vector
#' @note this function uses a different mechanism from ez.labels.set(x,"") which works only for value labels: haven style ("labels") or foreign style ("value.labels")
#' @export
ez.clattr = function(x, col=NULL, attrs=c('variable.labels', 'label','value.labels','labels'), ...) {
    .each.col(x, col, function(e) {
        # attributes(x) <- NULL  # this is not desirable because some attributes are needed, eg, $class, $level, $names
        for (a in attrs) {attr(e,a) = NULL}
        e
    })
}

#' copy attr of a df or vector, save as a list of list, or list respectively
#' @param x a data frame or a vector
#' @param col evaluated by \code{\link{ez.selcol}}(x,col). Or, NULL=all cols.
#' @param attrs variable label: c('variable.labels', 'label'); value labels: c('value.labels', 'labels'). run names(attributes(x)) to see all attributes. But be cautionous that some attributes are "dangerous" to directly copy and paste this way (eg., levels,class)
#' @param ... not used
#' @return a list of list (x is df), or list (x is vector). Works fine even if x, its col, does not have attrs.
#' @export
ez.copyattr = function(x, col=NULL, attrs=c('label', 'labels'), ...) {
    if (is.data.frame(x)) return(lapply(if (is.null(col)) x else x[ez.selcol(x,col)], ez.copyattr, attrs=attrs))
    result = list()
    for (a in attrs) { result[[a]] = attr(x,a,exact=TRUE) }
    return(result)
}

#' paste attr to a df or vector, from a list of list, or list respectively
#' @param x a data frame or a vector
#' @param col evaluated by \code{\link{ez.selcol}}(x,col). Or, NULL=all cols.
#' @param attrs a list of list ($sex $sex$label $sex$labels for df) or list ($label $labels for vector). Works fine even if the list or list of list is empty, or if list has $sex $race but df has 'sex', no 'race'
#' \cr when only two parameters passed in, will be interpreted as (x,attrs) with col=NULL
#' \cr e.g., attrs=list(sex=list(labels=c("male"=1,"female"=2))
#' @param ... not used
#' @return a new data frame or vector
#' @export
ez.pasteattr = function(x, col=NULL, attrs=NULL, ...) {
    # when col names is not in names(attrs), ez.pasteattr(vector,NULL,NULL) essentially returns vector itself
    # if names(attrs) has more than col names, because of looping over each col, this is fine.
    if (!is.data.frame(x)) {
        for (a in names(attrs)) { attr(x,a) = attrs[[a]] }
        return(x)
    }
    # only two parameters passed in
    if (is.null(attrs)) {attrs=col; col=NULL}
    cols = if (is.null(col)) names(x) else ez.selcol(x,col)
    x[cols] = lapply(cols, function(e) ez.pasteattr(x[[e]],attrs=attrs[[e]]))
    return(x)
}

#' kinda like filter(), but the order of rows are in the order of values
#' @param df a data frame
#' @param col a single col name
#' @param values elements; see note
#' @param nomatch if 0, not return a row for the nomatch; if NA/NULL, return NA.
#' @return a new data frame with rows in df[[col]] matching the elements of values. row names are normal (1:nrow)
#' @note works best if values contains exactly the same elements as df[[col]], and neither contain duplicate values
#' \cr Actually, duplicated elements in values OK, will be mathched multiple times. Duplicates in df[[col]] will be picked using first match. For example, df[[col]] has two rows id1_col2, id1_col1, values = c(id1,id1), then returns two rows id1_col2, id1_col2.
#' @export
ez.match = function(df, col, values, nomatch=0) {
    .check.col(df,col)
    # https://stackoverflow.com/a/11977256/2292993
    df[match(values, df[[col]], nomatch=nomatch),,drop=FALSE]
}

#' similar to ez.match
#' @inheritParams ez.match
#' @note Two differences from ez.match:
#' \cr 1. intersect(unique(values),df[[col]]) will be used to match.
#' \cr 2. Duplicates in df[[col]] will be kept in order.
#' \cr For example, df[[col]] has two rows id1_col2, id1_col1, values = c(id1,id1), then returns two rows id1_col2, id1_col1.
#' @export
ez.match2 = function(df, col, values) {
    .check.col(df,col)
    values = dplyr::intersect(unique(values),df[[col]])
    values = stats::setNames(data.frame(values), col)
    theAttr = ez.copyattr(df,col)
    values = ez.pasteattr(values,col,theAttr)

    # both merge, left_join, join are problematic somehow??--further testing needed
    # res = merge(vec,df,by=col,all.x=TRUE,sort=FALSE)
    # res = dplyr::left_join(vec,df,by=col)
    # res = plyr::join(vec,df,by=col,type='left',match='all')
    # res = merge.with.order(vec,df,by=col,all.x=TRUE,keep_order=1)

    # still use left_join
    values$id... = seq_len(nrow(values))
    df$id.... = seq_len(nrow(df))
    res = dplyr::left_join(values,df,by=col) %>% dplyr::arrange(id...,id....) %>% dplyr::select(-id...,-id....)
    return(res)
}
