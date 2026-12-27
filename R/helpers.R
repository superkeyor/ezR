# shared by the other files, not exported

# the see also of the data functions, used in their documentation with @eval
.see.dplyr = function() {
    link = function(pkg, names) paste(sprintf('\\code{\\link[%s]{%s}}',pkg,names), collapse=', ')
    paste(c('@seealso', link('tidyr',c('gather','spread','separate','unite')),
        paste('\\cr', link('dplyr',c('select','slice','distinct','arrange','summarise','count','mutate','group_by'))),
        paste('\\cr', link('dplyr',c('left_join','right_join','inner_join','full_join','semi_join','anti_join'))),
        paste('\\cr', link('dplyr',c('intersect','union','setdiff','bind_rows','bind_cols')))), collapse='\n')
}

# applies f to a vector, or to columns of a data frame (col as in ez.selcol, NULL=all). Keeps the attributes of the data frame
.each.col = function(x, col, f) {
    if (!is.data.frame(x)) return(f(x))
    if (is.null(col)) {
        x[] = lapply(x, f)
    } else {
        cols = ez.selcol(x, col)
        x[cols] = lapply(x[cols], f)
    }
    x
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
