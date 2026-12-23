# variable labels and value labels

# SPSS-like variable and value labels, on top of the sjlabelled package.
# haven style: attributes "label" (variable) and "labels" (values) of a column
# foreign style: attribute "variable.labels" of the data frame and "value.labels" of a column

.rename.attr = function(x,old,new){
    value = attr(x, old, exact = TRUE)
    attr(x, old) = NULL
    attr(x, new) = value
    x
}

# sjlabelled only knows the haven style
.haven.labels = function(x) {
    if (is.data.frame(x)) {x[] = lapply(x, .haven.labels); return(x)}
    if (is.null(attr(x,'value.labels',exact=TRUE))) x else .rename.attr(x, 'value.labels', 'labels')
}

#' get value labels, wrapper of \code{\link[sjlabelled]{get_labels}}
#' @details see also \code{\link[sjlabelled]{get_values}}
#' \cr include.values, how values are returned, as named vector = "as.name" or "n" or "as.prefix" or "p"
#' \cr attr.only = T, only search attributes, T desired (if F, also search factor levels, character strings)
#' \cr include.non.labelled, if T, values without labels (when less labels than values) will also be included in the returned labels
#' \cr returns NULL if no value labels attribute
#' @param x df or var (I generally use x as var)
#' @param include.values how values are returned, see details
#' @param attr.only whether to only search attributes, see details
#' @param include.non.labelled whether to include values without labels, see details
#' @param ... passed to \code{\link[sjlabelled]{get_labels}}
#' @note returned vector values are the labels with vector names being initial values in x. This is flipped as you would get directly from attr(,"labels",exact=T)
#' @eval .see.dplyr()
#' @family data transformation functions
#' @export
ez.labels.get = function(x, include.values='n', attr.only=TRUE, include.non.labelled=FALSE, ...){
    result=sjlabelled::get_labels(.haven.labels(x), values=include.values, attr.only=attr.only, non.labelled=include.non.labelled, ...)
    return(result)
}

#' @rdname ez.labels.get
#' @export
ez.getlabels=ez.labels.get

#' set value labels, wrapper of \code{\link[sjlabelled]{set_labels}}
#' @param x a vector or a data frame
#' @param valuelabels a named vector of values, eg, c("male"=1,"female"=2), see note
#' @param force.labels ignored with a named vector, see \code{\link[sjlabelled]{set_labels}}
#' @param force.values ignored with a named vector, see \code{\link[sjlabelled]{set_labels}}
#' @param ... passed to \code{\link[sjlabelled]{set_labels}}
#' @return a new changed var
#' @note The usage of the original function is a bit confusing. Here, I summarize:
#' \cr 1) Always use a named vector for valuelabels, in which case force.labels and force.values will be ignored
#' \cr valuelabels:
#' \cr 1 4 5 9 do not have to all appear in x, that is, you can assign more labels than values (or vice versa, assign less labels)
#' \cr notice the particular order and symbol: "strongly agree" <- 1
#' \cr ez.labels.set(x, c("strongly agree"=1,"totally disagree"=4,"refused"=5,"missing"=9))
#' \cr This format is flipped from the results directly from ez.getlabels
#' \cr
#' \cr 2) when valuelabels="", essentially clear value labels attribute
#' \cr
#' \cr 3) if no exisiting attr, using haven style: labels
#' \cr
#' \cr 4) though x could be df, I generally use x as var
#' \cr
#' \cr example: df$gradelevel = ez.setlabels(df$gradelevel, c("freshman"=1,"Sophomore"=2,"Junior"=3,"Senior"=4))
#' @eval .see.dplyr()
#' @family data transformation functions
#' @export
ez.labels.set = function(x, valuelabels, force.labels=FALSE, force.values=FALSE, ...){
    if (is.null(valuelabels)) valuelabels = ''    # both clear the labels
    result=sjlabelled::set_labels(.haven.labels(x), labels=valuelabels, force.labels=force.labels, force.values=force.values, ...)
    return(result)
}

#' @rdname ez.labels.set
#' @export
ez.setlabels=ez.labels.set

#' get variable label
#' @param x a df: (efc), or a single var: (efc$e42dep)
#' @param col evaluated by \code{\link{ez.selcol}}(x,col). Or, NULL=all cols. returns only labels for specified cols of the df (ignored if x is a var)
#' @return a named character vector (if x is df), or character (if x is a single var)
#' \cr If df has no variable label for all variables or for specified cols, returns NULL. If df has label for some variables, returns a string vector with some "".
#' \cr If a single variable has no label, returns NULL
#' @note if df uses foreign style 'variable.labels' and
#' \cr because of renaming, new col name is not in 'variable.labels',
#' \cr the function will not retrieve label for that new col name during the process, which is obvious
#' @eval .see.dplyr()
#' @family data transformation functions
#' @export
ez.label.get = function(x,col=NULL){
    if (is.data.frame(x)) {
        result = vapply(x, function(v) {lab = attr(v,'label',exact=TRUE); if (is.null(lab)) '' else as.character(lab)[1]}, '')
        # foreign style. It may name columns that were deleted, and lack those that were added or renamed
        foreign = attr(x,'variable.labels',exact=TRUE)[names(x)]
        result[!is.na(foreign)] = foreign[!is.na(foreign)]
    } else {
        result = sjlabelled::get_label(x)
    }
    if (is.data.frame(x) & !is.null(col)) {col=ez.selcol(x,col); result=result[col]}
    if (all(ez.is.empty(result))) {result=NULL}
    return(result)
}

#' @rdname ez.label.get
#' @export
ez.getlabel=ez.label.get

#' set variable label, wrapper of \code{\link[sjlabelled]{set_label}}
#' @param x var or df
#' @param label if x is var, single vector; if x is df, vector of the same length as ncol(df), or a named vector of equal or smaller length--eg, c('var lab 1'='var1', 'var lab 3'='var3'), in this case only change var1 and var3, the rest unchanged. If "" or NULL, essentially clear label attribute
#' @return a new changed df
#' @note if no exisiting attr, using haven style: label
#' @eval .see.dplyr()
#' @family data transformation functions
#' @export
ez.label.set = function(x,label=NULL){
    if (!is.data.frame(x)) {
        result = sjlabelled::set_label(x,label)
    } else {
        # label is NULL, '' or unnamed vector
        if (is.null(names(label))) {
            result = sjlabelled::set_label(x,label)
        } else {
            cols = label
            labs = names(label)
            for (i in 1:length(cols)) {
                col = cols[i]
                y = x[[col]]
                # attr() assignment changes numeric to atomic
                attr(y, 'label') = labs[i]
                x[[col]] = y
            }
            result = x
        }
    }
    return(result)
}

#' @rdname ez.label.set
#' @export
ez.setlabel=ez.label.set

#' swap variable label mode, in general, mode 2 (col attr, haven style, "label") is preferred to mode 1 (df attr, foreign style, "variable.labels")
#' @param df a data frame
#' @param mode 1: returned df uses df attribute, attr(df,'variable.labels')
#' \cr Pros(+) same: slicing df rows, but not cols (df[1:10,])
#' \cr Cons(-) mess: rename column, change df structure (eg, left_join)
#' \cr
#' \cr 2: returned df uses column attribute, attr(df[[col]],'label')
#' \cr Pros(+) same: rename column, change df structure (eg, left_join)
#' \cr Cons(-) mess: slicing df rows, but not cols (df[1:10,])
#' \cr
#' \cr 1: foreign: variable.labels (as df attributes), value.labels
#' \cr 2: haven: label = variable label, labels = value labels
#' @export
ez.label.swap = function(df, mode=2) {
    if (mode==1) {
        lbls = ez.label.get(df)
        df[]=lapply(df, function(x) {attr(x,'label') = NULL; return(x)})
        attr(df,'variable.labels') = lbls
    } else if (mode==2) {
        # if df uses foreign style 'variable.labels' and
        # because of renaming, new col name is not in 'variable.labels',
        # the function will not retrieve label for that new col name during the process, which is obvious
        lbls = ez.label.get(df)
        if (!is.null(lbls)) {
            for (j in colnames(df)) {
                lbl = lbls[[j]]  # or unname(lbls[j])
                if (lbl == '') lbl = NULL
                attr(df[[j]],'label') = lbl
            }
            attr(df,'variable.labels') = NULL
        } else {
            df[]=lapply(df, function(x) {attr(x,'label') = NULL; return(x)})
            attr(df,'variable.labels') = NULL
        }
    }
    return(df)
}

#' @rdname ez.label.swap
#' @export
ez.swaplabel=ez.label.swap

#' swap value labels format, to be consistent, haven style ("labels", mode 2) is preferred to foreign ("value.labels", mode 1)
#' @param df a data frame
#' @param mode 1: foreign, "value.labels";  2: haven, "labels"
#' \cr
#' \cr 1: foreign: variable.labels (as df attributes), value.labels
#' \cr 2: haven: label = variable label, labels = value labels
#' @export
ez.labels.swap = function(df, mode=2) {
    if (mode==1) df[]=lapply(df,.rename.attr,old="labels",new="value.labels")
    if (mode==2) df[]=lapply(df,.rename.attr,old="value.labels",new="labels")
    return(df)
}

#' @rdname ez.labels.swap
#' @export
ez.swaplabels=ez.labels.swap
