# variable labels and value labels

# SPSS-like variable and value labels, stored as attributes.
# haven style, used everywhere in ezR: attributes "label" (variable) and "labels" (values) of a column
# foreign style: attribute "variable.labels" of the data frame and "value.labels" of a column

# foreign style to haven style, for a vector or a data frame
.haven.labels = function(x) {
    if (is.data.frame(x)) {
        # by name: it may have columns that were deleted, and lack those that were added or renamed
        foreign = attr(x, 'variable.labels', exact=TRUE)
        attr(x, 'variable.labels') = NULL
        x[] = lapply(x, .haven.labels)
        for (i in which(names(x) %in% names(foreign))) {
            lab = foreign[[names(x)[i]]]
            if (!ez.is.empty(lab)) attr(x[[i]], 'label') = lab
        }
        return(x)
    }
    labs = attr(x, 'value.labels', exact=TRUE)
    if (is.null(labs)) return(x)    # may be in haven style already
    attr(x, 'value.labels') = NULL
    attr(x, 'labels') = labs
    x
}

# the value labels of a vector as c(label=value), in the order of the values. NULL if there are none.
# The values have the type of x, for a factor numbers if its codes are
.value.labels = function(x) {
    labs = attr(.haven.labels(x), 'labels', exact=TRUE)
    labs = labs[!is.na(labs)]
    if (!length(labs)) return(NULL)
    if (is.character(labs) && !is.character(x)) {
        numbers = suppressWarnings(as.numeric(labs))
        # not "01", which would no longer be the same as the level
        if (identical(as.character(numbers), as.vector(labs))) labs = stats::setNames(numbers, names(labs))
    }
    labs[order(labs)]
}

# all codes as text, those of the data and those with a label: numbers in their order, other text by the alphabet
.codes = function(x, labs=.value.labels(x)) {
    codes = unique(c(if (is.factor(x)) levels(x) else as.character(sort(unique(as.vector(x)))), as.character(labs)))
    codes = codes[!is.na(codes)]
    numbers = suppressWarnings(as.numeric(codes))
    codes[order(if (anyNA(numbers)) codes else numbers)]
}

# the label of each code. A code without a label is its own
.code2label = function(codes, labs) {
    found = match(codes, as.character(labs))
    ifelse(is.na(found), codes, names(labs)[found])
}

# sets both kinds of labels of a vector, NULL removes them. labels is c(label=value)
.put.labels = function(x, labels, label) {
    if (!is.null(labels)) labels = stats::setNames((if (is.character(x)) as.character else if (is.numeric(labels)) as.numeric else as.vector)(labels), names(labels))
    attr(x, 'labels') = labels
    # in order, and as numbers if the values are
    attr(x, 'labels') = .value.labels(x)
    attr(x, 'label') = if (!ez.is.empty(label)) label
    x
}

#' get, set or copy variable labels and value labels, as in SPSS
#' @description A variable label describes a variable: age is "Age in years". Value labels describe its values: 1 is male, 2 is female.
#' \cr ez.label.var gets or sets the variable label, ez.label.val the value labels. With only x they get, with a second argument they set.
#' \cr ez.label.copy puts labels back after a function that lost them.
#' @details The labels are stored as the attributes "label" and "labels" of each column, as in the haven package.
#' Labels of the foreign package, which are stored in another way, are found too, and are changed to these attributes when labels are set or copied.
#' \cr
#' \cr Some functions of base R lose the labels without a message. The best way is not to lose them:
#'
#' \tabular{ll}{
#'   loses labels \tab keeps them \cr
#'   d[d$age>20,], subset \tab ez.select(d, age>20), dplyr::filter \cr
#'   d[1:10,], head \tab dplyr::slice(d, 1:10) \cr
#'   d[order(d$age),] \tab ez.sort(d, age), dplyr::arrange \cr
#'   merge \tab dplyr::left_join \cr
#'   na.omit \tab ez.dropna(d) \cr
#'   factor, as.numeric, as.character \tab ez.2factor, ez.num, ez.2value, ez.2char \cr
#'   rbind (only of factors), dplyr::bind_rows \tab no other function: d2 = ez.label.copy(d2, d) directly after it \cr
#'   ifelse, dplyr::case_when, ez.recode \tab the values are new: set their labels with ez.label.val \cr
#' }
#' Copy directly after the function that lost them. After codes were changed, the value labels of the old data are wrong for the new codes.
#' \cr
#' \cr To convert the values with their labels: \code{\link{ez.2label}} (1 becomes male), \code{\link{ez.2factor}},
#' \code{\link{ez.2value}}, \code{\link{ez.2char}}
#' @param x a data frame or a single variable (df$age)
#' @param label for a single variable, one text.
#' \cr for a data frame, a vector with the labels as names, eg, c('Age in years'='age', 'Body height'='height'): other columns do not change.
#' The other way around works too: c('age'='Age in years'). Or without names, a label for each column
#' \cr "" or NULL removes the labels
#' @param labels a vector with the labels as names, eg, c("male"=1,"female"=2). There can be labels for values that are not in x,
#' and values without a label. For a data frame, all columns get them
#' \cr The other way around works too: c("1"="male","2"="female"). Or without names, a label for each value, from the lowest to the
#' highest, or in the order of the levels of a factor
#' \cr "" or NULL removes the labels
#' @param src where the labels come from: a data frame, whose columns are found by name, or a single variable. If it has no label, x keeps its own
#' @return With only x, the labels, or NULL if there are none. ez.label.var: one text, or for a data frame a vector with the column names as names,
#' and "" for a column without a label. ez.label.val: a vector with the values as names, or for a data frame a list with those of each column
#' \cr Otherwise the new data frame or variable
#' @note To see or remove other attributes, use base R: \code{attributes(x)} shows all, \code{attr(x, "name") = NULL} removes one.
#' Of a data frame, these are the attributes of the data frame itself. For a column, use \code{attr(df$age, "name") = NULL}
#' @examples
#' d = data.frame(age=c(20,30,40), sex=c(1,2,2))
#' d = ez.label.var(d, c("Age in years"="age"))         # set
#' d$sex = ez.label.val(d$sex, c("male"=1,"female"=2))
#' ez.label.var(d)                                      # get: c(age="Age in years", sex="")
#' ez.label.val(d$sex)                                  # c("1"="male", "2"="female")
#' ez.2label(d$sex)                                     # male female female
#'
#' d2 = d[1:2,]                                         # the labels are lost
#' d2 = ez.label.copy(d2, d)
#'
#' d = ez.label.var(d, ""); d = ez.label.val(d, "")     # remove all
#' @seealso \code{\link{ez.guide}} for the recommended steps from reading to saving, \code{\link{ez.2label}}, \code{\link{ez.reads}}, \code{\link{ez.saves}}
#' @family data transformation functions
#' @export
ez.label.var = function(x, label){
    x = .haven.labels(x)
    if (missing(label)) {
        result = if (is.data.frame(x)) vapply(x, function(v) {lab = attr(v,'label',exact=TRUE); if (is.null(lab)) '' else as.character(lab)[1]}, '') else attr(x,'label',exact=TRUE)
        return(if (!all(ez.is.empty(result))) result)
    }
    set = function(e, lab) {attr(e,'label') = if (!ez.is.empty(lab)) lab; e}
    if (!is.data.frame(x)) {
        if (length(label)>1) stop('a single variable has only one variable label. For labels of its values, use ez.label.val')
        return(if (is.null(x)) x else set(x, as.vector(label)))
    }
    if (is.null(label) || identical(as.vector(label),'')) label = rep('',ncol(x))
    cols = names(label)
    if (is.null(cols)) {
        if (length(label)!=ncol(x)) stop(sprintf("%d labels for %d columns: name them, eg, c('Age in years'='age')", length(label), ncol(x)))
        at = seq_along(x); labs = label
    } else {
        # c('Age in years'='age'), or else c('age'='Age in years')
        if (all(label %in% names(x)) || !all(cols %in% names(x))) {labs = cols; cols = label} else labs = label
        if (!all(cols %in% names(x))) stop('no such column: ', toString(setdiff(cols,names(x))))
        at = match(cols, names(x))
    }
    for (i in seq_along(at)) x[[at[i]]] = set(x[[at[i]]], labs[[i]])
    x
}

#' @rdname ez.label.var
#' @export
ez.label.val = function(x, labels){
    x = .haven.labels(x)
    if (missing(labels)) {
        if (is.data.frame(x)) return(lapply(x, function(e) ez.label.val(e)))
        labs = .value.labels(x)
        return(if (!is.null(labs)) stats::setNames(names(labs), labs))
    }
    if (is.data.frame(x)) return(.each.col(x, NULL, function(e) ez.label.val(e,labels)))
    if (is.null(x)) return(x)
    if (is.list(labels)) stop('labels must be a vector, eg, c("male"=1,"female"=2)')
    codes = .codes(x, NULL)
    is.num = function(v) !anyNA(suppressWarnings(as.numeric(v)))
    if (length(labels)==0 || is.null(names(labels)) && identical(as.vector(labels),'')) {
        labels = NULL
    } else if (is.null(names(labels))) {
        if (is.factor(x)) {x = ez.factordrop(x); codes = if (is.num(codes)) .codes(x,NULL) else levels(x)}
        if (length(labels)!=length(codes)) stop(sprintf('%d labels for the %d values %s: name them, eg, c("male"=1)', length(labels), length(codes), toString(codes,width=60)))
        labels = stats::setNames(codes, labels)
    } else if (if (is.num(codes)) is.num(names(labels)) && !is.num(labels) else !any(labels %in% codes) && any(names(labels) %in% codes)) {
        # c("1"="male")
        labels = stats::setNames(names(labels), labels)
    }
    .put.labels(x, labels, ez.label.var(x))
}

#' @rdname ez.label.var
#' @export
ez.label.copy = function(x, src){
    if (is.data.frame(x)!=is.data.frame(src)) stop('x and src must both be data frames, or both single variables')
    x = .haven.labels(x); src = .haven.labels(src)
    if (is.data.frame(x)) {
        for (col in intersect(names(x),names(src))) x[[col]] = ez.label.copy(x[[col]], src[[col]])
        return(x)
    }
    .put.labels(x, .value.labels(if (is.null(.value.labels(src))) x else src), ez.label.var(if (is.null(ez.label.var(src))) x else src))
}
