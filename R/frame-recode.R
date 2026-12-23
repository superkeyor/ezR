# conversion between label, factor, value and character; recoding and replacing

#' factor 2 char
#' @description convert a column of factor type (or all factor columns) in a data frame into character type as.character(). Check with is.factor(). If not is.factor(), remain untouched.
#' @details Both value and variable label attributes will be kept when converting variables to characters.
#' @param x a data frame or a vector/col
#' @param col internally evaluated by eval('dplyr::select()')
#' \cr        if x is a data frame, col is specified (e.g., "cond"), convert that col only.
#' \cr        if x is a data frame, col is unspecified (i.e., NULL default), convert all possible factor cols in x
#' \cr        if x is not a data frame, col is ignored
#' @return a character vector or a data frame with changed col(s)
#' @note ez.2char only coverts factor, ez.str coverts all types, both use as.character
#' @seealso \code{\link{ez.str}}
#' @family data transformation functions
#' @export
ez.2char = function(x, col=NULL){
    .each.col(x, col, function(e) {
        if (!is.factor(e)) return(e)
        result = ez.labels.set(as.character(e), ez.flipflop(ez.labels.get(e)), force.labels=TRUE)
        ez.label.set(result, ez.label.get(e))
    })
}

#' e=e, f=f, g/h/i->i, j=j, k=k
#' @description number ef[(0/1)]|   \{attr number g(0/1) / factor attr number h[0/1]\}-->factor char i[girl/boy]   |char jk[(girl/boy)]
#' @details Variable label will be kept, but value labels will be removed to avoid confusion after converting to factor.
#' \cr wrapper of \code{\link[sjlabelled]{as_label}}
#' @param x a data frame or a vector
#' @param col internally evaluated by eval('dplyr::select()')
#' \cr        if x is a data frame, col is specified (e.g., "cond"), convert that col only
#' \cr        if x is a data frame, col is unspecified (i.e., NULL default), convert all possible cols in x
#' \cr        if x is not a data frame, col is ignored
#' @param add.non.labelled  logical, if TRUE, values without associated value label (ie, more values than "labels", hence not all values are labelled.) will also be converted to labels (as is). If FALSE, non-labelled values are converted to NA
#' @param drop.na (jerry: do not use) if TRUE, all types of missing value codes are converted (is_na attr) into NA before x is converted as factor. If FALSE, ignore is_na attr, missing values will be left as their original codes.
#' @param prefix Logical, if \code{TRUE}, the value labels used as factor levels
#'          will be prefixed with their associated values.
#' @param ... passed to \code{\link[sjlabelled]{as_label}}
#' @return a factor with string as its levels or a data frame with changed col(s)
#' @note See also \code{\link{ez.factorname}}
#' @examples
#' e=c(1,2); f=factor(1:2)
#' g=c(0,0,1,1,1,0); attr(g,'value.labels') <- c(boy=1,girl=0)
#' h=factor(c(0,0,1,1,1,0)); attr(h,'labels') <- c(boy=1,girl=0)
#' i=factor(c('girl','girl','boy','boy','boy','girl'))
#' j=c('x','y'); k=factor(c('x','y'))
#'
#' # ez.2label: e=e, f=f, g/h/i->i, j=j, k=k
#' # ez.2value: e=e, f(0,1)<-f[1,2], g<-g/h/i/j/k
#' # ez.2factor: ef->f, g/h->h, i=i, factor[x,y,z]<j/k
#' @family data transformation functions
#' @export
ez.2label = function(x, col=NULL, add.non.labelled=TRUE, drop.na=FALSE, prefix=FALSE, ...){
    .each.col(x, col, function(e) {
        sjlabelled::as_label(.haven.labels(ez.factorelevel(e)), add.non.labelled=add.non.labelled, drop.na=drop.na, prefix=prefix, ...)
    })
}

#' ef->f, g/h->h, i=i, factor[x,y,z]<j/k
#' @description number e->f[(0/1)]|   attr number g(0/1)-->factor attr number h[0/1]   |factor char i[girl/boy]   |char j->k[(girl/boy)]
#' @details Variable label will be kept. wrapper of \code{\link[sjlabelled]{as_factor}}
#' @param x a data frame or a vector/col
#' @param col internally evaluated by eval('dplyr::select()')
#' \cr        if x is a data frame, col is specified (e.g., "cond"), convert that col only
#' \cr        if x is a data frame, col is unspecified (i.e., NULL default), convert all possible cols in x
#' \cr        if x is not a data frame, col is ignored
#' @param add.non.labelled    Logical, if TRUE, non-labelled values also get value labels.
#' @param drop.na Logical, if TRUE, all types of missing value codes are converted into NA before x is converted as factor. If FALSE, missing values will be left as their original codes.
#' @param ref.lvl Numeric, specifies the reference level for the new factor. Use this parameter if a different factor level than the lowest value should be used as reference level. If NULL, lowest value will become the reference level. The codes do not change, only the order of the levels.
#' @param ... not used
#' @return a factor with number as its levels or a data frame with changed col(s)
#' @examples
#' e=c(1,2); f=factor(1:2)
#' g=c(0,0,1,1,1,0); attr(g,'value.labels') <- c(boy=1,girl=0)
#' h=factor(c(0,0,1,1,1,0)); attr(h,'labels') <- c(boy=1,girl=0)
#' i=factor(c('girl','girl','boy','boy','boy','girl'))
#' j=c('x','y'); k=factor(c('x','y'))
#'
#' # ez.2label: e=e, f=f, g/h/i->i, j=j, k=k
#' # ez.2value: e=e, f(0,1)<-f[1,2], g<-g/h/i/j/k
#' # ez.2factor: ef->f, g/h->h, i=i, factor[x,y,z]<j/k
#' @family data transformation functions
#' @export
ez.2factor = function(x, col=NULL, add.non.labelled=TRUE, drop.na=FALSE, ref.lvl=NULL, ...){
    .each.col(x, col, function(e) {
        e = .haven.labels(ez.factorelevel(e))
        if (drop.na) e = haven::zap_missing(e)
        e = sjlabelled::as_factor(e, add.non.labelled=add.non.labelled)
        # only the order of the levels changes, not the codes
        if (!is.null(ref.lvl)) {
            labs = attr(e,'labels',exact=TRUE); lab = attr(e,'label',exact=TRUE)
            e = stats::relevel(e, ref=as.character(ref.lvl))
            attr(e,'labels') = labs; attr(e,'label') = lab
        }
        e
    })
}

#' e=e, f(0,1)<-f[1,2], g<-g/h/i/j/k
#' @description number e<-f[(0/1)]|   attr number g(0/1)<--factor attr number h[0/1] / factor char i[girl/boy] / char j/k[(girl/boy)]
#' @details Variable label will be kept. opposite of \code{\link{ez.2factor}}, \code{\link{ez.2label}}  wrapper of \code{\link[sjlabelled]{as_numeric}}
#' @param x a data frame or a vector/col
#' @param col internally evaluated by eval('dplyr::select()')
#' \cr        if x is a data frame, col is specified (e.g., "cond"), convert that col only
#' \cr        if x is a data frame, col is unspecified (i.e., NULL default), convert all possible cols in x
#' \cr        if x is not a data frame, col is ignored
#' @param start.at starting index, i.e. the lowest numeric value of the variable's value range.
#' \cr If NULL, the lowest value of the returned numeric variable corresponds to the lowest factor level (if factor is numeric, eg, factor(1:2)->c(1,2))
#' \cr or to 1 (if factor levels are not numeric, factor(c('girl','boy'))->c(2,1)).
#' \cr
#' \cr Attention: ez.2value(c('','2','1'),start.at = NULL) -> c(1,3,2),  ez.2value(c('','2','1'),start.at = 0) -> c(0,2,1)
#' \cr
#' \cr To keep consistent with other R functions (eg, lm which converts numeric/non-numeric factor to values starting from 0), set start.at=0 in ez.2value(), then factor(1:2)->c(0,1), factor(c('girl','boy'))->c(1,0)
#' \cr in lm() the coding (0,1) vs.(1,2) does not affect slope, but changes intercept (but a coding from 1,2->1,3 would change slope--interval difference matters)
#' @param keep.labels keep the value labels
#' @param ... passed to \code{\link[sjlabelled]{as_numeric}}
#' @return a numeric variable or a data frame with changed col(s)
#' \cr if x is a factor with normal chars, will be converted to 1 2 3 etc, see the example
#' \cr if x, however, is a factor with chars of numbers ez.2value(c("2","4","6.3"),start.at=NULL), will be converted to (2 4 6.3) etc, see the example
#' @examples
#' e=c(1,2); f=factor(1:2)
#' g=c(0,0,1,1,1,0); attr(g,'value.labels') <- c(boy=1,girl=0)
#' h=factor(c(0,0,1,1,1,0)); attr(h,'labels') <- c(boy=1,girl=0)
#' i=factor(c('girl','girl','boy','boy','boy','girl'))
#' j=c('x','y'); k=factor(c('x','y'))
#'
#' # ez.2label: e=e, f=f, g/h/i->i, j=j, k=k
#' # ez.2value: e=e, f(0,1)<-f[1,2], g<-g/h/i/j/k
#' # ez.2factor: ef->f, g/h->h, i=i, factor[x,y,z]<j/k
#'
#' ez.2value(c('','2','1'),start.at = NULL) # -> c(1,3,2)
#' ez.2value(c('','2','1'),start.at = 0) # -> c(0,2,1)
#' ez.num(c('','2','1')) # -> c(NA,2,1)
#' ez.2value(c("2","4","6.3"),start.at=NULL)  # -> (2.0 4.0 6.3)
#' ez.2value(factor(c("2","4","7.3")),start.at=0)  # -> (0.0 2.0 5.3)
#' # for consistent and easy convertion, consider to use ez.num(c("2","4","7.3")), ez.num(factor(c("2","4","7.3")), force=T) in this case
#' @seealso \code{\link{ez.num}}
#' @family data transformation functions
#' @export
ez.2value = function(x, col=NULL, start.at=0, keep.labels=TRUE, ...){
    .each.col(x, col, function(e) {
        e = .haven.labels(ez.factorelevel(e))
        result = sjlabelled::as_numeric(e, start.at=start.at, keep.labels=keep.labels, ...)
        # labels of text values: sjlabelled names the new codes by the old values
        labs = attr(e,'labels',exact=TRUE); new = names(attr(result,'labels',exact=TRUE))
        if (is.character(labs) && !is.null(new)) names(attr(result,'labels')) = ifelse(new %in% labs, names(labs)[match(new,labs)], new)
        # numbers as text ("3","10"): sjlabelled puts the names in the order of the levels, but the codes in the order of the numbers
        if (keep.labels && (is.factor(e) || is.character(e)) && !all(is.na(e)) && !anyNA(suppressWarnings(as.numeric(as.character(e[!is.na(e)]))))) {
            codes = sort(unique(as.vector(result))); old = as.character(e)[match(codes,as.vector(result))]
            attr(result,'labels') = stats::setNames(codes, ifelse(old %in% labs, names(labs)[match(old,labs)], old))
        }
        result
    })
}

#' change factor level order in a df
#' @description does not change factor label; only changes the order of printing out
#' @param x data frame or vector, factor or non-factor
#' @param col a single column name, quoted string, ignored when x is not a data frame
#' @param ord "az","za"--alphabetic;
#' \cr "as"--as is, appearance;
#' \cr c("small","medium","large")--specified level order
#' \cr "col2"    --another column in az    (ignored if x is not a data frame)
#' \cr "col2:az" --another column in az    (ignored if x is not a data frame)
#' \cr "col2:za" --another column in za    (ignored if x is not a data frame)
#' @param print2scr print what is done
#' @return a new df, factor (non-factor->factor)
#' @note if x df, pass (x,col,ord);  if x not df, pass (x,ord), or (x,ord=)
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
    labels = ez.labels.get(x)
    varlab = attr(x,'label',exact=TRUE)
    if (!is.factor(x)) {
        if (print2scr) cat(sprintf('converting %s to factor via factor()...\n',class(x)))
        x = factor(x)
    }
    if (length(ord)>1) {
        x = factor(x, ord)
    } else {
        x = switch(as.character(ord),
            as = factor(x, unique(as.character(x))),
            az = factor(x, levels(factor(x))),
            za = factor(x, rev(levels(factor(x)))),
            x)
    }
    x = ez.labels.set(x, ez.flipflop(labels[levels(x)]), force.labels = TRUE)
    attr(x,'label') = varlab
    return(x)
}

#' change factor level names in a df
#' @param x data frame or vector, factor or non-factor
#' @param col a single column name, quoted string, ignored when x is not a data frame
#' @param orn new level names coresponding to levels(x), eg, c("one","two","three")
#' @param print2scr print what is done
#' @return a new df, factor (non-factor->factor)
#' @note if x df, pass (x,col,orn);  if x not df, pass (x,orn), or (x,orn=). Because of the change, will remove value labels attr
#' @seealso \code{\link{ez.recode}}, \code{\link{ez.recode2}}, \code{\link{ez.replace}}, \code{\link{ez.replacewhen}}, \code{\link{ez.2label}}, \code{\link{ez.factorname}}, \code{\link{ez.strreplace}}, \code{\link{ez.strrev}}, \code{\link{ez.regexprep}}, \code{\link{ez.regexprepi}}
#' @references \href{http://www.cookbook-r.com/Manipulating_data/Renaming_levels_of_a_factor/}{Cookbook R: Renaming levels of a factor}
#' @export
ez.factorname = function(x, col, orn=NULL, print2scr=TRUE){
    if (is.data.frame(x)) {
        .check.col(x,col)
        x[[col]] = ez.factorname(x[[col]], orn, print2scr=print2scr)
        return(x)
    }

    if (is.null(orn)) orn = col
    varlab = attr(x,'label',exact=TRUE); labs=ez.getlabels(x); firstTwo=x[1:2]
    if (!is.factor(x)){
        if (print2scr) cat(sprintf('converting %s to factor via factor()...\n',class(x)))
        x = factor(x)
    }
    labs=labs[levels(x)]
    x = factor(x)   # factor() removes value labels, if exist
    levels(x) = orn
    if (print2scr) {
        labs = sprintf('%-36s', paste0(names(labs), '[', labs, ']'))
        cat('Renamed level names: \n')
        cat(paste0(labs, ' --> ', orn, collapse = '\n'), '\n')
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

#' reset factor levels
#' @description reset factor levels in a factor, df (all) cols after its levels have been modified (eg, after using dplyr::filter)
#' relevel a factor in order to reflect its new levels
#' does not change factor label (try to keep input factor order)
#' has not effect on (ie, make no change to) a non-factor object
#' @param x data frame or vector, factor
#' @param col column name(s) to eval('dplyr::select()'); ignored when x is not a data frame. NULL=all cols
#' @param print2scr print what is done
#' @return a new df, factor, vector (has no effect on (ie, make no change to) a non-factor object)
#' @export
ez.factorelevel = function(x, col=NULL, print2scr=FALSE) {
    if (is.data.frame(x)) return(.each.col(x, col, function(e) ez.factorelevel(e,print2scr=print2scr)))
    # only if there are levels without data
    if (!is.factor(x) || nlevels(x)==length(unique(as.character(x)[!is.na(x)]))) return(x)
    if (print2scr) cat(sprintf('resetting factor levels for factor %s...\n',deparse1(substitute(x))))
    varlab = attr(x,'label',exact=TRUE)
    labs = ez.getlabels(x)
    x = factor(x, .match.order(unique(as.character(x)), levels(x)))
    attr(x,'label') = varlab
    return(ez.setlabels(x,ez.flipflop(labs)))
}

# rules like in https://cran.r-project.org/web/packages/Deducer/Deducer.pdf, prepared by .recode()
.recode_helper = function(x, recodes) {
    is.fac = is.factor(x); from = if (is.fac) as.character(x) else x
    Lo = if (is.fac) levels(x)[1] else if (is.numeric(x)) min(x,na.rm=TRUE) else ""
    Hi = if (is.fac) levels(x)[nlevels(x)] else max(x,na.rm=TRUE)
    # values are written as R code in the rules: 1, 'a', c(1,2), NA
    value = function(text) eval(str2lang(text), list(Lo=Lo,Hi=Hi))
    # signs within quotes do not count
    has = function(text, what) grepl(what, gsub("'[^']*'|\"[^\"]*\"", "", text))

    rules = strsplit(recodes, ";")[[1]]
    rules = strsplit(rules[nzchar(trimws(rules))], "->")
    is.else = vapply(rules, function(rule) has(rule[1],"else"), NA)
    to = from; kept = levels(x); added = NULL
    for (rule in rules[is.else]) {
        added = value(rule[2])
        to[] = added; kept = NULL
    }
    for (rule in rules[!is.else]) {
        target = value(rule[2])
        if (has(rule[1],":")) {
            limits = lapply(strsplit(rule[1],":")[[1]], value)
            if (is.fac) {
                # between two levels, in the order of the levels
                pos = match(unlist(limits), levels(x)); rule = paste(rule,collapse="->")
                if (is.na(pos[1])) stop(paste("Lower value in range not a valid factor level.",rule))
                if (is.na(pos[2])) stop(paste("upper value in range not a valid factor level.",rule))
                if (pos[2]<pos[1]) stop(paste("Upper value must be ordered after lower value in the factor ordering.",rule))
                set = levels(x)[pos[1]:pos[2]]
                hit = from %in% set
            } else {
                if (is.character(x)) warning("Recoding a range of characters may not do what you think it does.\n Example: '15' is less than '9'.")
                set = NULL
                hit = (from >= limits[[1]] & from <= limits[[2]]) %in% TRUE
            }
        } else {
            set = value(rule[1])
            hit = from %in% set
        }
        # always by the original values, so that 'a'='b';'b'='a' swaps them
        to[hit] = target
        kept = setdiff(kept, set); added = c(added, target)
    }
    if (is.fac) {
        lvls = union(levels(x)[levels(x) %in% c(kept,added)], added)
        to = factor(to, lvls[!is.na(lvls)])
        attr(to,'label') = attr(x,'label',exact=TRUE)
    }
    return(to)
}

#' recode
#' @description Recodes one single according to a set of rules. Recommends for numeric (single value or range change)
#' \cr\cr ez.recode replaces the original var with recoded var;
#' \cr ez.recode2 saves orignal var as var_ori, and then recodes var
#' \cr see also \code{\link{ez.replace}}, recommends for numeric (single value change), characters, factors
#' \cr keep data type whenever possible, remove value labels attr of col (otherwise could be inconsistent), but variable label is kept for numeric, character, factors etc.
#' @details recodes contains a set of recoding rules separated by ";". There are several different types of recoding rules:
#' \itemize{
#'  \item The simplest codes one value to another. If we wish to recode 1 into 2, we could use the rule "1=2;".
#'  \item A range of values can be coded to a single value using "1:3=4;". This rule would code all values between 1 and 3 inclusive into 4. For factors, a value is between two levels if it is between them in the factor ordering. One sided ranges can be specified using the lo and hi key words (e.g."lo:3=0; 4:hi=1"). hi=Hi=HI=max, lo=Lo=LI=min, :=thru=Thru=THRU (mimic SPSS recode syntax)  -> can replace = as well. if multiple ranges overlap, the latter one prevails. 1:3=1;3:5=2 (3->2 finally).
#'  \item Default conditions can be coded using "else." For example, if we wish to recode all values >=0 to 1 and all values <0 to missing, we could use ("0:hi=1; else=NA"). "else" includes missing values, put NA=NA first to keep them. the \code{"else"}-token should be the last argument in the \code{recodes}-string.
#'   \item Variable label attributes (see, for instance, \code{\link{get_label}}) are preserved if exists, however, value label attributes are removed (makes sense, right)
#'   \item the rec function in sjmisc does not work well with double numbers (eg, 3.59)
#' }
#' \cr
#' \cr ====================================================================================
#' \cr recommends \code{\link{ez.replace}} to change characters, factors
#' \cr ====================================================================================
#' \cr Works with characters/factors as well e.g., ('Gr',"'U1'='U';'U2'='U';'R1'='R';'R2'='R'")
#' \cr characters to number does not work directly e.g., ('Gr',"'U1'=2;'U2'=3")  --> 2, 3 are converted to "2", "3" (char of number)
#' \cr but number to character works directly, char->char, factor->factor
#' \cr for factors, no need to reset levels (auto reset)
#' \cr The conclusion is: numeric<->numeric without quote
#' \cr but if the new value is quoted character, then numeric->char, char->char, factor->factor
#' \cr See the example section for more detail.
#' @param df data.frame to be recoded
#' @param col the name of var to be recoded, must be a string in quotes ""
#' @param recodes Definition of the recoding rules. See details
#' @return a new df, old one does not change
#' @examples
#' data<-data.frame(a=rnorm(100),b=rnorm(100),male=rnorm(100)>0)
#' ez.recode(data, "a", "hi = 1")
#' ez.recode(data, "a", "lo:0 = 0;0:hi = 1;")
#' ez.recode(data, "b", "lo:0 = 0;0:hi = 1;")
#' ez.recode(data, "a", "lo:0 = 'low';0:hi = 1;")
#'          #a was numeric type, now is character type
#'          #note: for hi=1, the 1 is not even quoted
#'          #can be quoted hi='1', but it does not matter here
#' data <- ez.recode(data,"male", "1 = 'Male';FALSE = 'Female';else = NA;")
#'          #both 1 and TRUE = 'Male' work
#'          #the last semicolon; after NA is not necessary
#'          #male was initially a logic type, now is a character type
#'
#' data=data.frame(a=c('r1','r2'))
#' ez.recode(data,'a','"r1"="3"')
#'          # a was factor wih level ("r1","r2"), now still a factor, with level ("3","r2")
#' ez.recode(data,'a','"r1"=3')
#'          # a was factor wih level ("r1","r2"), now still a factor, with level ("3","r2")
#' ez.recode(data,'a','"r1"=3;"r2"=4')
#'          # a was factor wih level ("r1","r2"), now still a factor, with level ("3","4")
#' @eval .see.dplyr()
#' @author Jerry Zhu modified from Ian Fellows (pkg Deducer) adapted from code by John Fox (car)
#' @family data transformation functions
#' @export
ez.recode = function(df, col, recodes){
    df[[col]] = .recode(df, col, recodes)
    return(df)
}

#' @rdname ez.recode
#' @export
ez.recode2 = function(df, col, recodes){
    ori = paste0(col,'_ori')
    newVar = .recode(df, col, recodes)
    df[[ori]] = df[[col]]
    df[[col]] = newVar
    return(ez.move(df, sprintf('%s after %s', ori, col)))
}

# recode one column, returns the new vector
.recode = function(df, col, recodes) {
    .check.col(df,col)
    # translate SPSS-like syntax to that of .recode_helper, but leave quoted values such as 'low' or 'a=b' alone
    quoted = gregexpr("'[^']*'|\"[^\"]*\"", recodes)
    syntax = regmatches(recodes, quoted, invert=TRUE)[[1]]
    syntax = gsub("\\b(lo|min)\\b", "Lo", syntax, ignore.case=TRUE)
    syntax = gsub("\\b(hi|max)\\b", "Hi", syntax, ignore.case=TRUE)
    syntax = gsub("=", "->", syntax, fixed=TRUE)
    syntax = gsub("\\s+thru\\s+", ":", syntax, ignore.case=TRUE)
    values = c(regmatches(recodes, quoted)[[1]], "")
    recodes = paste0(syntax, values, collapse="")

    newVar = .recode_helper(df[[col]],recodes)
    # the old value labels do not apply to the new values
    attr(newVar,'labels') = NULL
    attr(newVar,'value.labels') = NULL
    return(newVar)
}

#' replace a single value in data frame with another value
#' @description replace within one or more than one columns, or entire data frame (ie, all columns)
#' \cr keep data type whenever possible, var label and value labels are also kept, but notice that value labels might be incomplete because of the insertion of new unlabelled value
#' @details smilar to \code{\link{ez.recode}}num->num (if get replaced with another num), numeric->char (if get replaced with a char), char->char, factor->factor (factor internally converted to char then back to factor)
#' \cr wrapper of df[[col]][which(df[[col]]==old)] = new
#' \cr a=c(1,2,3); a[which(a=='usb')] <-'cup'; a    # the assign of a char (even though no match) will change a to char of "1" "2" "3"!
#' \cr a=c(1,2,3); a[which(a==4)] <-'cup'; a        # a changes a to char as well
#' \cr a=c(1,2,3); a[which(a==4)] <-3.1; a          # a changes a to double
#' \cr a=c(1,'2',3); a[which(a==1)] <-4; a          # here a=c(1,'2',3)->c('1','2','3'), then '1'==1 TRUE, because 1 converted to '1', finally 4 converted to '4' assigned
#' \cr a=c(1,2,3); a[which(a=='1')] <-4; a          # same logic, but the returned a is still numeric
#' \cr Thus, the conclusion is: alawys better to not quote numbers. It is not compatible, could auto convert.
#' \cr bottom line: the new val determines outcome even without match
#' \cr But my script protects that; data type remains unchanged if there is no match
#' \cr logic is tricky TRUE=='TRUE', FALSE=='FALSE' return TRUE; always convert them first to num, eg, mutate(preterm=as.integer(delivery_ega<37.0)) and then start from there.
#' @param df data frame
#' @param col column name evaluated by eval('dplyr::select()'), can be single, or multiple/vector eg, c('col1','col2'). If skipped (not provided, ie, three-parameter format), all columns used
#' @param old old value (e.g., -Inf, NA), can only be single, not multiple/vector. Note would not differentiate 5.0 and 5
#' @param new new value (e.g., NA), can only be single, not multiple/vector
#' @param print2scr print what is done
#' @return a new df, old one does not change
#' @note when 4 parameters provided, it is recognized as (df,col,old,new)
#' \cr when 3 parameters provided, it is recognized as (df,old,new)
#' see example
#' @examples
#' data=data.frame(a=factor(c(1,2)))
#' ez.replace(data,'a',1,3) %>% .$a
#' ez.replace(data,'a',1,'abc') %>% .$a
#'           # a was factor with level (1,2), now is factor with level (2,3), (2 abc)
#'
#' data=data.frame(a=c('r1','r2'))
#' ez.replace(data,'a','r1',3) %>% .$a
#'           # a was factor with level ('r1','r2'), now is factor with level ('3','r2')
#'
#' data=data.frame(a=c('r1','r2'),stringsAsFactors = F)
#' ez.replace(data,'a','r1',3) %>% .$a
#' ez.replace(data,'a','r1',NA) %>% .$a
#'           # a was char, now is still char, (NA counted here as char)
#'
#' data=data.frame(a=c(1,2))
#' ez.replace(data,'a',1,111) %>% .$a
#' ez.replace(data,'a',1,NA) %>% .$a
#'           # a was numeric, now is still numeric, (NA counted here as numeric)
#'
#' ez.replace(data,'a',1,'111') %>% .$a
#' ez.replace(data,'a',1,'abc') %>% .$a
#'           # a was numeric, now is character
#'
#' data=iris[1:10,]; data[1,2]=NA; data[2,5]=NA; data[4,'Species']='versicolor'; data[6,'Species']='virginica'; data['TV']='COBY'
#' ez.replace(data,c('Sepal.Width','Petal.Length','Petal.Width','Species'),NA,3.1415)
#' ez.replace(data,NA,3.1415)
#'           # Species was factor, now is numeric (factor->numeric)
#' ez.replace(data,NA,'replaced')
#'           # Sepal.Width was numeric, now is char
#'           # Species was factor, now is char (factor->char of num)
#' ez.replace(data,5.1,3.14)
#'           # Sepal.Length was numeric, now is still numeric
#' ez.replace(data,'TV','COBY','Mac')
#'           # TV was char, now is still char
#' ez.replace(data,'COBY','Mac')
#'           # TV was char, now is still char
#' ez.replace(data,'setosa','flower')
#'           # Species was factor, now is still factor (notice, levels changed)
#' @seealso \code{\link{ez.recode}}, \code{\link{ez.recode2}}, \code{\link{ez.replace}}, \code{\link{ez.replacewhen}}, \code{\link{ez.2label}}, \code{\link{ez.factorname}}, \code{\link{ez.strreplace}}, \code{\link{ez.strrev}}, \code{\link{ez.regexprep}}, \code{\link{ez.regexprepi}}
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

    for (col in ez.selcol(df,col)) {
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
    lab = ez.getlabel(v); labs = ez.getlabels(v)
    # for factor, you cannot directly assign if the new val is not alredy in the levels, otherwise get "invalid factor level, NA generated"
    new = if (is.factor(v)) as.character(v) else v
    new[rows] = newval
    # UA=c('c','a','b'); UB=c('b','c','d'); # desired output: c('b','c','a')
    if (is.factor(v)) new = factor(new, .match.order(unique(new), unique(lvls)))
    ez.setlabels(ez.setlabel(new,lab), ez.flipflop(labs))
}

#' replace when
#' @description replace a df: eg, when pt_num=1220, let baby_num=3,baby_name='Bennnnnnn'
#' \cr keep data type whenever possible, var label and value labels are also kept, but notice that value labels might be incomplete because of the insertion of new unlabelled value
#' @details smilar to \code{\link{ez.recode}}num->num (if get replaced with another num), numeric->char (if get replaced with a char), char->char, factor->factor (factor internally converted to char then back to factor)
#' \cr wrapper of df[[col]][theRow] = new
#' \cr df[theRow,col]=new  # this syntax works also, but df[145:146,2,drop=F]=4 says unused arg drop=F
#' \cr whether the number in pt_num=1220 should be quoted or not, see \code{\link{ez.replace}} for comparison logic details. The conclusion is: alawys better to not quote numbers.
#' @param df df
#' @param print2scr print what is done
#' @param ... pt_num=1220,baby_num=3,baby_name='Bennnnnnn',the first element is used as condition to pinpoint the row(s) (multiple matched rows allowed), the rest as cols to be replaced. Quotes around col names are optional, 'pt_num'=1220.
#' @return a new df
#' @examples
#' df=ez.replacewhen(nicu,pt_num=1220,baby_num=3,baby_name='Ben')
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
