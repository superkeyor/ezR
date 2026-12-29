# shared by the other files, not exported

# the see also of the data functions, used in their documentation with @eval
.see.dplyr = function() {
    link = function(pkg, names) paste(sprintf('\\code{\\link[%s]{%s}}',pkg,names), collapse=', ')
    paste(c('@seealso', link('tidyr',c('gather','spread','separate','unite')),
        paste('\\cr', link('dplyr',c('select','slice','distinct','arrange','summarise','count','mutate','group_by'))),
        paste('\\cr', link('dplyr',c('left_join','right_join','inner_join','full_join','semi_join','anti_join'))),
        paste('\\cr', link('dplyr',c('intersect','union','setdiff','bind_rows','bind_cols')))), collapse='\n')
}

# applies f to a vector, or to columns of a data frame (col as in ez.colsel, NULL=all). Keeps the attributes of the data frame
.each.col = function(x, col, f) {
    if (!is.data.frame(x)) return(f(x))
    if (is.null(col)) {
        x[] = lapply(x, f)
    } else {
        cols = ez.colsel(x, col)
        x[cols] = lapply(x[cols], f)
    }
    x
}

# checks an argument that is one of these words, or several of them, and lists the words if it is not
.choice = function(x, words, several=FALSE) {
    name = deparse(substitute(x))
    if (is.character(x) && length(x)>0 && (several || length(x)==1) && all(x %in% words)) return(x)
    stop(sprintf('%s is %s"%s", not %s', name, if (several) 'one or more of ' else 'one of ', paste(words,collapse='", "'), paste(deparse(x),collapse=' ')), call.=FALSE)
}

# makes the trimmed values of the factor old a factor again. Levels without data are removed.
# An order that is not the alphabet is kept, eg, that of the codes
.trimmed.factor = function(values, old) {
    lvls = levels(old)
    if (identical(lvls,sort(lvls))) factor(values, ordered=is.ordered(old)) else factor(values, intersect(trimws(lvls),values), ordered=is.ordered(old))
}

# text and factors: spaces around the values and the labels trimmed, na.strings to NA (NULL=none). Keeps the labels, except those of na.strings
.blank2na = function(x, na.strings) {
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

    factored = is.factor(x); old = x
    # trimws will convert factor to character
    x = trimws(x,'both')
    x[x %in% na.strings] = NA
    if (factored) x = .trimmed.factor(x, old)

    # NULL removes the attr, but '' results in empty attr
    attr(x, 'label') = lab
    attr(x, 'labels') = labs1
    attr(x, 'value.labels') = labs2
    return(x)
}

# Inf, -Inf and NaN to NA. Text stays as it is
.nan2na = function(x) {
    if (is.null(x) || is.character(x) || is.list(x)) return(x)
    x[!is.finite(x)] = NA
    return(x)
}

# for functions that work on exactly one column
.check.col = function(df, col) {
    if (length(col)!=1 || !is.character(col) || !is.element(col,colnames(df))) stop('Is your col single exisiting character?')
}

# the arguments of the running function fun, whose environment is env, to call it again with .again()
.args = function(fun, env, ...) c(mget(setdiff(names(formals(fun)),'...'), envir=env), list(...))

# calls fun again with some of its arguments changed
.again = function(fun, args, ...) {
    new = list(...)
    args[names(new)] = new
    do.call(fun, args)
}

.compact = function(x) Filter(Negate(is.null), x)

# show results (excel etc)? The option can be overwritten by 'debug' passed to a function. Not set: only if there is a user to see them
.debug.on = function(debug=NULL) if (is.null(debug)) !isFALSE(getOption('debug',interactive())) else isTRUE(as.logical(debug))

# the arguments of the ez.save functions. ok: data is what kind says
.check.save = function(data, path, kind, ok) {
    if (!ok) stop("Cannot save this ", class(data)[1], ": it must be ", kind, call.=FALSE)
    if (!is.character(path) || length(path)!=1) stop("path must be one file name, not ", class(path)[1], call.=FALSE)
}

# temp excel file, deleted by the caller
.temp.xlsx = function(prefix) tempfile(pattern=paste0(prefix,'_',ez.moment(),'_'), fileext=".xlsx")

# give some time to open the file and then on.exit will delete it
# although OS will be able to auto clean temp files later on
.show.xlsx = function(file) {
    ez.open(file)
    ez.sleep(6)
}

# if duplicated col names, the main codes would crash with weird reasons. duplicated row names are fine
.stop.duplicated.cols = function(df) {
    names = ez.duplicated(colnames(df),value=TRUE)
    if (length(names)>0) stop(sprintf('I cannot proceed. Duplicated col names found: %s\n', toString(names)))
}

# runs code with a fixed seed, so that methods that use random numbers give the same result each time.
# The random numbers of the user continue as if nothing had happened
.keep.seed = function(code) {
    old = get0('.Random.seed', envir=globalenv(), inherits=FALSE)
    on.exit(if (is.null(old)) rm('.Random.seed', envir=globalenv()) else assign('.Random.seed', old, envir=globalenv()))
    set.seed(20190117)
    code
}

# reads a cmd like "y|x z", the only place that knows how it is written
# forms: what the function accepts, written as in its help. Their letters are the names in the result:
#   .cmd("mpg|cyl am", c("y|x","y|x z")) is list(y="mpg", x="cyl", z="am", covar=NULL, bars=1, vars=c("mpg","cyl","am"))
# "+a+b" is any number of covariates, they are in covar. bars is the number of | in the form, vars has all variables in order
# As in a formula of R, "~" after y and "+" before covariates are always right, and spaces around the signs do not matter.
# In forms with "y|x", "|" is the same as "~" there. A comma between columns is the same as a space, except in "y|x,g".
# Anything else stops and lists the forms
# df: the variables must be its columns. NULL=not checked, because they can also be selections as in ez.colsel, eg, "y~a:c" or "y~a,c"
.cmd = function(cmd, forms, df=NULL) {
    if (!is.character(cmd) || length(cmd)!=1 || is.na(cmd)) stop('cmd must be one text like "', forms[1], '"', call.=FALSE)
    # without df it can be part of a selection, eg, "y~c(a,b)"
    comma = any(grepl(',',forms,fixed=TRUE))
    name = if (comma) '[^~|+, ]+' else '[^~|+ ]+'
    tidy = gsub('\\s*([~|+,:])\\s*', '\\1', ez.trim(if (comma || is.null(df)) cmd else gsub(',',' ',cmd,fixed=TRUE)))
    shape = function(s) gsub('(\\+v)+', '+v', gsub(name,'v',s))
    form = forms[shape(forms) %in% c(shape(tidy), sub('~','|',shape(tidy),fixed=TRUE))]
    if (length(form)!=1) stop(sprintf('cmd "%s" cannot be used here. It can be: %s', cmd, paste(sprintf('"%s"',forms),collapse=', ')), call.=FALSE)

    split = function(s) regmatches(s, gregexpr(paste0('[+]?',name), s))[[1]]
    vars = split(tidy); covar = startsWith(vars,'+')
    letters = split(form); letters = letters[!startsWith(letters,'+')]
    vars = sub('+', '', vars, fixed=TRUE)
    unknown = if (!is.null(df)) setdiff(vars, colnames(df))
    if (length(unknown)) stop(sprintf('cmd "%s": the data has no column %s', cmd, toString(unknown)), call.=FALSE)
    c(stats::setNames(as.list(vars[!covar]),letters),
      list(covar=if (any(covar)) vars[covar], bars=lengths(regmatches(form,gregexpr('|',form,fixed=TRUE))), vars=vars))
}

# the forms of a regression: y~x, with covariates, and with 1, 2, ... bars before the groups z
.cmd.regression = function(bars) {
    c(outer(c('y~x','y~x+a+b'), c('',paste0(strrep('|',seq_len(bars)),'z')), paste0))
}
