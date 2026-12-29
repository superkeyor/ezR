# conversion between label, factor, value and character; recoding and replacing

#' convert factors to text, a vector or columns of a data frame
#' @details The variable label and value labels are kept. What is not a factor does not change.
#' @param x a data frame or a vector
#' @param col the columns to convert if x is a data frame, evaluated by \code{\link{ez.colsel}}. NULL=all factor columns
#' @return a character vector or a data frame with changed columns
#' @note \code{\link{ez.str}} converts all types, ez.2char only factors
#' @examples
#' ez.2char(factor(c("b","a")))
#' @seealso \code{\link{ez.str}}
#' @family data transformation functions
#' @export
ez.2char = function(x, col=NULL){
    .each.col(x, col, function(e) {
        if (!is.factor(e)) return(e)
        .put.labels(as.character(e), .value.labels(e), ez.label.var(e))
    })
}

#' replace codes with their value labels, eg, 0 and 1 with girl and boy
#' @details The result is a factor whose levels are the labels. A factor without value labels, or numbers and text without them, do not change.
#' \cr The variable label is kept. The value labels are removed, because they are now the values.
#' \cr The levels are in the order of the codes, or in the order of the levels of a factor if this was changed. Labels of codes that
#' are not in the data are levels too.
#'
#' \tabular{llll}{
#'   x \tab ez.2label \tab ez.2factor \tab ez.2value \cr
#'   1, 2 \tab no change \tab factor 1, 2 \tab no change \cr
#'   factor 1, 2 \tab no change \tab no change \tab 1, 2 \cr
#'   0, 1 with labels girl, boy \tab factor girl, boy \tab factor 0, 1 with labels \tab no change \cr
#'   factor 0, 1 with labels girl, boy \tab factor girl, boy \tab no change \tab 0, 1 with labels \cr
#'   factor boy, girl \tab no change \tab no change \tab 0, 1 with labels boy, girl \cr
#'   text "x", "y" \tab no change \tab factor x, y \tab 0, 1 with labels x, y \cr
#' }
#' @param x a data frame or a vector
#' @param col the columns to convert if x is a data frame, evaluated by \code{\link{ez.colsel}}. NULL=all columns
#' @param add.non.labelled what happens to values without a label, if others have one: TRUE keeps them as they are, FALSE makes them NA
#' @param drop.na (jerry: do not use) TRUE turns user-defined missing values of SPSS into NA before, FALSE keeps their codes
#' @param prefix TRUE puts the code before the label, eg, "[1] boy"
#' @param print2scr print a message if there are no value labels at all, so that nothing changed
#' @return a factor or a data frame with changed columns
#' @examples
#' x = c(0,0,1,1); attr(x,'labels') = c(girl=0, boy=1)
#' ez.2label(x)     # girl girl boy boy
#' ez.2factor(x)    # 0 0 1 1, a factor
#' ez.2value(ez.2label(x))
#' @seealso \code{\link{ez.label.val}} to set the labels, \code{\link{ez.2factor}}, \code{\link{ez.2value}}, \code{\link{ez.factorname}}
#' @family data transformation functions
#' @export
ez.2label = function(x, col=NULL, add.non.labelled=TRUE, drop.na=FALSE, prefix=FALSE, print2scr=TRUE){
    found = FALSE
    result = .each.col(x, col, function(e) {
        e = .haven.labels(ez.factordrop(e)); labs = .value.labels(e)
        if (is.null(labs)) return(e)
        found <<- TRUE
        if (drop.na) e = haven::zap_missing(e)
        codes = .codes(e, labs)
        # a factor can have its own order
        if (is.factor(e) && is.unsorted(match(levels(e),codes))) codes = unique(c(levels(e),codes))
        if (!add.non.labelled) codes = codes[codes %in% labs]
        text = .code2label(codes, labs)
        if (prefix) text = paste0('[',codes,'] ',text)
        # two codes can have the same label
        .put.labels(factor(text[match(as.character(e),codes)], unique(text), ordered=is.ordered(e)), NULL, ez.label.var(e))
    })
    # where they were lost cannot be known here, only that there are none
    if (print2scr && !found) ez.pprint('ez.2label: no value labels found, nothing changed. If there were some before, see ?ez.label.copy')
    result
}

#' convert numbers or text to a factor, and keep codes as levels
#' @details Unlike \code{\link{ez.2label}}, codes with value labels stay codes. There is a table of what each of these functions does.
#' \cr The variable label and value labels are kept.
#' @param x a data frame or a vector
#' @param col the columns to convert if x is a data frame, evaluated by \code{\link{ez.colsel}}. NULL=all columns
#' @param add.non.labelled TRUE gives also values without a label one
#' @param drop.na TRUE turns user-defined missing values of SPSS into NA before, FALSE keeps their codes
#' @param ref.lvl the level that becomes the first one, eg, as the reference group in a regression. NULL=the lowest value. The codes do not change, only the order of the levels
#' @param ... not used
#' @return a factor or a data frame with changed columns
#' @examples
#' ez.2factor(c(1,2,2))
#' ez.2factor(c(1,2,2), ref.lvl=2)    # levels 2, 1
#' x = c(0,0,1,1); attr(x,'labels') = c(girl=0, boy=1)
#' ez.2factor(x)                      # levels 0, 1, with the labels as attribute
#' @seealso \code{\link{ez.2label}}, \code{\link{ez.2value}}
#' @family data transformation functions
#' @export
ez.2factor = function(x, col=NULL, add.non.labelled=TRUE, drop.na=FALSE, ref.lvl=NULL, ...){
    .each.col(x, col, function(e) {
        e = .haven.labels(ez.factordrop(e))
        if (drop.na) e = haven::zap_missing(e)
        if (!is.factor(e)) {
            labs = .value.labels(e); lab = ez.label.var(e)
            if (add.non.labelled && !is.null(labs)) {codes = .codes(e,labs); labs = stats::setNames(codes, .code2label(codes,labs))}
            e = .put.labels(factor(e,exclude=c(NA,"NaN")), labs, lab)
        }
        # only the order of the levels changes, not the codes
        if (!is.null(ref.lvl)) {
            labs = attr(e,'labels',exact=TRUE); lab = attr(e,'label',exact=TRUE)
            e = stats::relevel(e, ref=as.character(ref.lvl))
            attr(e,'labels') = labs; attr(e,'label') = lab
        }
        e
    })
}

#' convert a factor or text to numbers: codes stay the same, words become 0, 1, 2 etc
#' @details There is a table of what each of these functions does in \code{\link{ez.2label}}.
#' \cr The variable label is kept, and the old levels (or their value labels) become value labels. Numbers do not change.
#' @param x a data frame or a vector
#' @param col the columns to convert if x is a data frame, evaluated by \code{\link{ez.colsel}}. NULL=all columns
#' @param start.at the lowest number of the result.
#' \cr NULL (default): levels that are all numbers stay these numbers: factor(1:2) becomes 1, 2.
#' Otherwise the levels count from 0: factor(c('girl','boy')) becomes 1, 0 (alphabetical order), like the coding of lm()
#' \cr 0: all start at 0, and numbers keep their distances: factor(c(1,2,4)) becomes 0, 1, 3
#' \cr
#' \cr In lm(), coding a variable as 0, 1 or as 1, 2 gives the same slope, but another intercept. The slope changes if the distance does, eg, from 1, 2 to 1, 3
#' @param keep.labels keep the old levels as value labels
#' @return numbers or a data frame with changed columns
#' @examples
#' ez.2value(factor(c('girl','boy')))                # 1 0
#' ez.2value(factor(c("2","4","7.3")))               # 2.0 4.0 7.3
#' ez.2value(factor(c("2","4","7.3")), start.at=0)   # 0.0 2.0 5.3
#' # empty text is a value like any other, for ez.num it is missing
#' ez.2value(c('','2','1'))                          # 0 2 1
#' ez.num(c('','2','1'))                             # NA 2 1
#' @seealso \code{\link{ez.num}}, \code{\link{ez.2factor}}, \code{\link{ez.2label}}
#' @family data transformation functions
#' @export
ez.2value = function(x, col=NULL, start.at=NULL, keep.labels=TRUE){
    .each.col(x, col, function(e) {
        e = .haven.labels(ez.factordrop(e))
        if (is.numeric(e)) return(e)
        shift = function(numbers) if (is.null(start.at) || all(is.na(numbers))) numbers else numbers - min(numbers,na.rm=TRUE) + start.at
        # TRUE/FALSE, dates
        if (!is.factor(e) && !is.character(e)) return(shift(as.numeric(e)))
        labs = .value.labels(e); lab = ez.label.var(e)
        e = as.factor(e)
        values = suppressWarnings(as.numeric(levels(e)))
        values = shift(if (anyNA(values)) seq_along(values)-1 else values)
        result = values[as.integer(e)]
        if (!keep.labels) return(result)
        .put.labels(result, stats::setNames(values, .code2label(levels(e),labs)), lab)
    })
}

#' change the order of the levels of a factor, eg, for a plot
#' @details Only the order of the levels changes, not the values. The variable label and value labels are kept.
#' @param x a data frame or a vector. What is not a factor becomes one
#' @param col name of one column. If x is a vector, the second argument is ord
#' @param ord the new order:
#' \cr "az", "za": alphabetical, or the reverse
#' \cr "as": as the values appear in the data
#' \cr c("small","medium","large"): this order. It can have levels that are not in the data. A level that is not named becomes NA,
#' but it is an error if there is also a name that is not in the data, probably a typo
#' \cr "col2", "col2:az" or "col2:za": the order of another column of the data frame
#' @param print2scr print what is done
#' @return a new data frame or factor
#' @examples
#' levels(ez.factorder(iris$Species, "za"))
#' levels(ez.factorder(iris$Species, c("virginica","setosa","versicolor")))
#' d = ez.factorder(iris, "Species", "Sepal.Width:za")
#' levels(d$Species)
#' @seealso \code{\link{ez.factorname}}, \code{\link{ez.factordrop}}
#' @export
ez.factorder = function(x, col, ord=NULL, print2scr=FALSE){
    if (is.data.frame(x)) {
        .check.col(x,col)
        if (is.null(ord)) return(x)
        # the order of another column, "age" or "age:za"
        if (length(ord)==1 && !ord %in% c('as','az','za')) {
            by = if (ord %in% names(x)) ord else strsplit(gsub(" ","",ord,fixed=TRUE),":",fixed=TRUE)[[1]]
            if (by[1] %in% names(x)) ord = unique(as.character(x[[col]])[order(x[[by[1]]],decreasing=by[2] %in% 'za')])
        }
        x[[col]] = ez.factorder(x[[col]], ord, print2scr=print2scr)
        return(x)
    }

    if (is.null(ord)) ord = col
    labs = .value.labels(x)
    varlab = attr(x,'label',exact=TRUE)
    if (!is.factor(x)) {
        if (print2scr) cat(sprintf('converting %s to factor via factor()...\n',class(x)))
        x = factor(x)
    }
    if (length(ord)==1 && ord %in% c('as','az','za')) {
        x = switch(as.character(ord),
            as = factor(x, unique(as.character(x))),
            az = factor(x, levels(factor(x))),
            za = factor(x, rev(levels(factor(x)))))
    } else {
        there = unique(as.character(x[!is.na(x)])); lost = setdiff(there, as.character(ord)); unknown = setdiff(as.character(ord), there)
        if (length(ord)==1 && length(lost)) stop(sprintf('unknown order "%s": use "az", "za", "as", all levels%s', ord, ', or for a data frame a column such as "age" or "age:za"'))
        if (length(lost) && length(unknown)) stop(sprintf('not in the data: %s. Without a place in the order: %s', toString(unknown), toString(lost)))
        x = factor(x, ord)
    }
    return(.put.labels(x, labs[labs %in% levels(x)], varlab))
}

#' rename the levels of a factor
#' @param x a data frame or a vector. What is not a factor becomes one
#' @param col name of one column. If x is a vector, the second argument is orn
#' @param orn the new names: c(old="new") for some levels, or without old names for all, in the order of levels(x), eg, c("one","two","three").
#' Levels that get the same name become one
#' @param print2scr print the old and new names
#' @return a new data frame or factor. The variable label is kept, value labels are removed
#' @examples
#' ez.factorname(factor(c(1,2,1)), c("one","two"))
#' d = ez.factorname(iris, "Species", c(setosa="S"))
#' d = ez.factorname(iris, "Species", c("A","B","C"))
#' @seealso \code{\link{ez.factorder}}, \code{\link{ez.recode}}, \code{\link{ez.replace}}, \code{\link{ez.2label}}
#' @references \href{http://www.cookbook-r.com/Manipulating_data/Renaming_levels_of_a_factor/}{Cookbook R: Renaming levels of a factor}
#' @export
ez.factorname = function(x, col, orn=NULL, print2scr=TRUE){
    if (is.data.frame(x)) {
        .check.col(x,col)
        x[[col]] = ez.factorname(x[[col]], orn, print2scr=print2scr)
        return(x)
    }

    if (is.null(orn)) orn = col
    varlab = attr(x,'label',exact=TRUE); labs=ez.label.val(x); firstTwo=x[1:2]
    if (!is.factor(x)){
        if (print2scr) cat(sprintf('converting %s to factor via factor()...\n',class(x)))
        x = factor(x)
    }
    lvls = levels(x)
    x = factor(x)   # factor() removes value labels, if exist
    # the old names, with value labels as code[label]
    old = levels(x)
    if (!is.null(labs)) old = sprintf('%s[%s]', old, labs[old])
    if (!is.null(names(orn))) {
        unknown = setdiff(names(orn), lvls)
        if (length(unknown)) stop(sprintf('not a level: %s. The levels are %s', toString(dQuote(unknown,FALSE)), toString(lvls)))
        hits = levels(x) %in% names(orn)
        orn = replace(levels(x), hits, orn[levels(x)[hits]])
    }
    levels(x) = orn
    if (print2scr) {
        cat('Renamed level names: \n')
        cat(paste0(sprintf('%-36s', old), ' --> ', orn, collapse = '\n'), '\n')
        cat('\nFirst two items:\n')
        cat(sprintf('%-36s --> %s\n', paste0(firstTwo,collapse=', '), paste0(x[1:2], collapse=', ')))
    }
    attr(x,'label') = varlab
    return(x)
}

# order values like a reference: those in the reference first, in its order, then the others
.match.order = function(values, reference) {
    c(reference[reference %in% values], values[!(values %in% reference)])
}

#' remove the levels of a factor that have no data, eg, after rows were filtered
#' @details The order of the other levels and the labels are kept. What is not a factor does not change.
#' @param x a data frame or a vector
#' @param col the columns if x is a data frame, evaluated by \code{\link{ez.colsel}}. NULL=all columns
#' @param print2scr print what is done
#' @return a new data frame or vector
#' @examples
#' d = iris[iris$Species!="setosa",]
#' levels(d$Species)                     # still 3
#' levels(ez.factordrop(d)$Species)    # 2
#' @seealso \code{\link{droplevels}}
#' @export
ez.factordrop = function(x, col=NULL, print2scr=FALSE) {
    if (is.data.frame(x)) return(.each.col(x, col, function(e) ez.factordrop(e,print2scr=print2scr)))
    # only if there are levels without data
    if (!is.factor(x) || nlevels(x)==length(unique(as.character(x)[!is.na(x)]))) return(x)
    if (print2scr) cat(sprintf('resetting factor levels for factor %s...\n',deparse1(substitute(x))))
    varlab = attr(x,'label',exact=TRUE)
    labs = .value.labels(x)
    x = factor(x, .match.order(unique(as.character(x)), levels(x)))
    return(.put.labels(x, labs, varlab))
}

#' change values of a column by rules
#' @description For single values, \code{\link{ez.replace}} does it without rules.
#' @details The rules are one string, like in SPSS: \code{"old=new; old=new"}. \code{->} can be used instead of \code{=}.
#' What can be on the left:
#' \itemize{
#'  \item a value: \code{"1=2"}, \code{"'a'='b'"}, or \code{"NA=0"} for missing values
#'  \item several values: \code{"c(1,3)=0"}
#'  \item a range with both ends: \code{"1:3=0"} or \code{"1 thru 3=0"}, which includes 2.5. For a factor, all levels from
#'  one to the other: \code{"'low':'mid'='x'"}
#'  \item \code{lo} or \code{min}, and \code{hi} or \code{max}: the smallest and the largest value, or the first and the last level,
#'  as in \code{"lo:0=0; 0:hi=1"}
#'  \item \code{else}: all that no other rule changes, wherever it stands. This includes missing values, unless there is a rule
#'  for them: \code{"NA=NA; else=1"}
#' }
#' All rules look at the old values, so \code{"1=2; 2=1"} swaps them. If several rules fit a value, the last one counts.
#'
#' Text needs quotes, numbers do not. A new value that is text turns a column of numbers into text, and a number becomes text in a
#' column of text. A factor stays a factor: levels that were changed are removed, new ones come last.
#'
#' The variable label is kept. Value labels are removed, because they describe the old values.
#' @param df data frame
#' @param col name of one column, in quotes
#' @param recodes the rules, see details
#' @param keep.old TRUE also keeps the old column, eg, sex as sex_old right after it
#' @return a new df, the old one does not change
#' @examples
#' d = data.frame(age=c(15,42,71,NA), sex=c("f","m","m","f"), dose=factor(c("low","mid","high","mid"), c("low","mid","high")))
#' ez.recode(d, "age", "lo thru 17=1; 18 thru 64=2; 65 thru hi=3")   # still numeric, NA stays NA
#' ez.recode(d, "age", "lo:17='minor'; NA=NA; else='adult'")         # now text
#' ez.recode(d, "sex", "'f'='female'; 'm'='male'")
#' ez.recode(d, "dose", "'mid':'high'='some'")                       # levels low, some
#' ez.recode(d, "sex", "'f'=0; 'm'=1", keep.old=TRUE)                # sex is "0" and "1", sex_old the old column
#' @eval .see.dplyr()
#' @family data transformation functions
#' @export
ez.recode = function(df, col, recodes, keep.old=FALSE){
    old = df[[col]]
    df[[col]] = .recode(df, col, recodes)
    if (keep.old) {
        name = paste0(col,'_old')
        if (name %in% names(df)) stop(sprintf('there is already a column %s', name))
        df[[name]] = old
        # right after the new one
        df = df[append(seq_len(ncol(df)-1), ncol(df), match(col,names(df)))]
    }
    return(df)
}

# the rules of ez.recode() as a list of list(from, to), both R code that is not evaluated yet. else is the name .else
.recode.rules = function(recodes) {
    # translate to R, except what is quoted. ~ is a range: unlike :, it comes after + and -, so that 0:hi-1 ends at hi-1
    quoted = gregexpr("'[^']*'|\"[^\"]*\"", recodes)
    code = regmatches(recodes, quoted, invert=TRUE)[[1]]
    words = c("\\b(lo|min)\\b"=".lo", "\\b(hi|max)\\b"=".hi", "\\belse\\b"=".else", "\\s*(\\bthru\\b|:)\\s*"="~")
    for (word in names(words)) code = gsub(word, words[[word]], code, ignore.case=TRUE, perl=TRUE)
    code = paste0(code, c(regmatches(recodes, quoted)[[1]], ""), collapse="")
    # R allows no empty rule, as in 1=2;;3=4
    code = gsub("^[;[:space:]]+", "", gsub(";[;[:space:]]*;", ";", code))
    rules = tryCatch(str2expression(code), error=function(e) stop("cannot read the rules ", recodes, "\n", conditionMessage(e), call.=FALSE))
    lapply(rules, function(rule) {
        sign = if (is.call(rule)) as.character(rule[[1]])[1] else ""
        # R turns 1->2 into 2<-1
        switch(sign, "="=list(from=rule[[2]], to=rule[[3]]), "<-"=list(from=rule[[3]], to=rule[[2]]),
            stop("not a rule like old=new: ", paste(deparse(rule), collapse=" "), call.=FALSE))
    })
}

# recode one column, returns the new vector
.recode = function(df, col, recodes) {
    .check.col(df,col)
    x = df[[col]]; lvls = levels(x)
    # of a factor, the levels are recoded, and what is missing
    old = if (is.factor(x)) c(lvls, NA) else x
    ends = if (is.factor(x)) lvls[c(1,length(lvls))] else if (all(is.na(x))) c(NA,NA) else range(x, na.rm=TRUE)
    value = function(code) eval(code, list(.lo=ends[1], .hi=ends[2], "~"=`:`), globalenv())

    # which old values a rule is for
    fits = function(from) {
        if (identical(from, quote(.else))) return(rep(TRUE, length(old)))
        if (!is.call(from) || !identical(from[[1]], as.name("~"))) return(old %in% value(from))
        a = value(from[[2]]); b = value(from[[3]])
        if (is.factor(x)) {
            at = match(c(a,b), lvls)
            if (anyNA(at)) stop("not a level of ", col, ": ", toString(c(a,b)[is.na(at)]), call.=FALSE)
            if (at[1]>at[2]) stop("the levels of ", col, " are in the order ", toString(lvls), ", so ", b, " cannot end a range from ", a, call.=FALSE)
            return(seq_along(old) %in% at[1]:at[2])
        }
        if (is.character(x)) warning("a range of text goes by the alphabet, where '15' comes before '9'", call.=FALSE)
        !is.na(old) & old>=a & old<=b
    }

    rules = .recode.rules(recodes)
    # a later rule goes before an earlier one, and any goes before else
    is.else = vapply(rules, function(rule) identical(rule$from, quote(.else)), NA)
    rules = c(rules[is.else], rules[!is.else])
    to = lapply(rules, function(rule) value(rule$to))
    winner = integer(length(old))
    for (i in seq_along(rules)) winner[fits(rules[[i]]$from)] = i
    new = old
    # also without a match, so that the type of the column does not depend on the data
    for (i in seq_along(rules)) new[winner==i] = to[[i]]

    if (is.factor(x)) {
        added = unlist(lapply(to, as.character))
        stay = lvls[winner[seq_along(lvls)]==0 | lvls %in% added]
        new = factor(new[ifelse(is.na(x), length(old), as.integer(x))], setdiff(c(stay,added), NA))
        attr(new,'label') = attr(x,'label',exact=TRUE)
    }
    # the old value labels do not apply to the new values
    attr(new,'labels') = NULL
    attr(new,'value.labels') = NULL
    return(new)
}

#' replace one value with another, in some or all columns of a data frame
#' @details For several values or ranges, see \code{\link{ez.recode}}.
#' \cr
#' \cr The type of a column changes only if it has to, and only if there is something to replace: numbers become text if new is text.
#' A factor stays a factor, with the new level in the place of the old one. The variable label and value labels are kept,
#' but the new value has no value label.
#' \cr
#' \cr Write numbers without quotes. R compares a number with text as text: 1=='1' is TRUE, and so is TRUE=='TRUE'.
#' 5 and 5.0 are the same.
#' @param df data frame
#' @param col the columns, evaluated by \code{\link{ez.colsel}}, eg, c('col1','col2'). Leave it out for all columns: ez.replace(df, old, new)
#' @param old the old value (eg, -Inf, NA), only one
#' @param new the new value (eg, NA), only one
#' @param print2scr print how many values are replaced
#' @return a new data frame, invisibly. The old one does not change
#' @examples
#' d = data.frame(id=1:3, score=c(1,999,NA), group=factor(c("a","b","a")), town=c("x","y","x"))
#' ez.replace(d, 999, NA)                # in all columns
#' ez.replace(d, 'score', NA, 0)$score   # 1 999 0
#' ez.replace(d, c('score','id'), 1, 5)
#' ez.replace(d, 'group', 'a', 'c')      # still a factor, levels c, b
#' ez.replace(d, 'score', 1, 'low')      # score is now text
#' @seealso \code{\link{ez.recode}}, \code{\link{ez.replacewhen}}, \code{\link{ez.factorname}}, \code{\link{ez.strreplace}}
#' @family data transformation functions
#' @export
ez.replace = function(df, col, old, new=NULL, print2scr=TRUE){
    # three parameters passed: (df, old, new)
    if (is.null(new)) {
        new=old;old=col
        hits = if (is.na(old)) is.na(df) else df==old
        if (print2scr) cat(sprintf('%5.0f values replaced in data frame (%s -> %s)\n', sum(hits,na.rm=TRUE), as.character(old), as.character(new)))
        return(invisible(ez.replace(df,colnames(df),old,new,print2scr=FALSE)))
    }

    for (col in ez.colsel(df,col)) {
        v = df[[col]]
        rows = which(if (is.na(old)) is.na(v) else v==old)
        if (print2scr && length(rows)>0) cat(sprintf('%5.0f values replaced in column %s (%s -> %s)\n', length(rows), col, as.character(old), as.character(new)))
        # the new level takes the place of the old one
        lvls = levels(v); lvls[lvls %in% old] = new
        df[[col]] = .set.values(v, rows, new, lvls)
    }
    return(invisible(df))
}

# puts newval in these rows of a column, keeps its type, labels and the order of the levels (new ones last)
.set.values = function(v, rows, newval, lvls=levels(v)) {
    lab = ez.label.var(v); labs = .value.labels(v)
    # for factor, you cannot directly assign if the new val is not alredy in the levels, otherwise get "invalid factor level, NA generated"
    new = if (is.factor(v)) as.character(v) else v
    new[rows] = newval
    # UA=c('c','a','b'); UB=c('b','c','d'); # desired output: c('b','c','a')
    if (is.factor(v)) new = factor(new, .match.order(unique(new), unique(lvls)))
    .put.labels(new, labs, lab)
}

#' change values in the rows that fit a condition, eg, all with a certain id
#' @details The type of a column and its labels are kept as in \code{\link{ez.replace}}.
#' @param df a data frame
#' @param print2scr print what is replaced
#' @param ... name=value pairs. The first one says which rows, the others are the columns to change there with their new values. Write numbers without quotes
#' @return a new data frame, invisibly
#' @examples
#' d = data.frame(id=1:3, age=c(20,30,40), name=c("Al","Bo","Cy"))
#' d = ez.replacewhen(d, id=2, age=31, name='Ben')    # in the row with id 2: age becomes 31, name Ben
#' @seealso \code{\link{ez.replace}}
#' @export
ez.replacewhen = function(df, print2scr=TRUE, ...) {
    values = list(...)
    id = names(values)[1]; is.row = df[[id]]==values[[1]]
    for (col in names(values)[-1]) {
        v = df[[col]]; newval = values[[col]]
        # when the old value is NA, != returns NA
        # https://stackoverflow.com/questions/16822426/r-dealing-with-true-false-na-and-nan
        differs = if (is.na(newval)) !is.na(v) else !((v==newval) %in% TRUE)
        rows = which(is.row & differs)
        if (length(rows)==0) next
        if (print2scr) {
            show = if (length(rows)==1) ez.print else ez.pprint
            show(sprintf('%d row(s) replaced when %s=%s in column %s (%s -> %s)',length(rows),id,toString(values[[1]]),col,toString(v[rows]),toString(newval)))
        }
        df[[col]] = .set.values(v, rows, newval)
    }
    return(invisible(df))
}
