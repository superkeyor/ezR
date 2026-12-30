# overview of data: ez.vi, ez.vx, ez.vv, ez.describe, ez.violinplot

# +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# stats
# +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
#' summary of each variable: missing values, number of different values, mean, quantiles, counts, by \code{\link[Hmisc]{describe}}
#' @param x a data frame, a vector, or what can be converted into a data frame
#' @examples
#' ez.describe(iris)
#' @seealso \code{\link{ez.vi}}, \code{\link{ez.vx}}
#' @export
ez.describe = function(x){
    if (!is.data.frame(x)) {(x = data.frame(x))}
    # flush otherwise not print large text
    # show(x)
    print(Hmisc::describe(x))
    flush.console()
    # print(summary(x))
    # flush.console()
    # cat('--------------------------------------------------------------------------------------------\n')
    # str(x)
    # flush.console()
}

# counts of each unique value (incl NA) in a data frame: value, n
.freqtable = function(v) {
    result = dplyr::count(data.frame(value=v), value)
    # ez.2label trick here, do not use the results from ez.labelval. would be in the same order to freqtable
    labels = if (is.null(.value.labels(v))) '' else paste0('[',ez.2label(result$value),']')
    result$text = paste0(result$value, rep(labels,length.out=nrow(result)))
    result
}

# mean, sd, min, max, sum of a vector. NA if it is not numeric or has no values
.number.summary = function(v) {
    # converted to numeric, to convert back to date: ez.date(origin='R')
    numbers = if ((is.numeric(v) || inherits(v,'Date')) && !all(is.na(v))) as.numeric(v[!is.na(v)])
    result = if (is.null(numbers)) list(mean=NA,sd=NA,min=NA,max=NA,sum=NA) else
        list(mean=mean(numbers),sd=sd(numbers),min=min(numbers),max=max(numbers),sum=sum(numbers))
    # sum not defined for "Date" objects
    if (inherits(v,'Date')) result$sum = NA
    lapply(result, as.numeric)
}

#' look at a data frame in Excel, with an overview of its rows and columns, like the variable view of SPSS
#' @details The file has three sheets.
#' \cr row: missing values and duplicates of each row
#' \cr col: values with their counts, label, type, missing values, duplicates, mean, SD, min, max and sum of each column
#' \cr dat: the data
#' \cr With overview=FALSE it has only the data, which is faster.
#' \cr
#' \cr With path, this file is saved, and not opened. Without path, a temporary file is opened in Excel and deleted after some seconds, unless debug mode is off.
#' @param df a data frame
#' @param temp start of the name of the temporary file
#' @param id name or number of the column that identifies a row: duplicates are looked for in it, and in all other columns together. NULL=the row names
#' @param path the Excel file to save. NULL=a temporary file
#' @param width maximum length of the text with the values and counts of a column. NULL=unlimited
#' @param incomparables passed to \code{\link{ez.duplicated}}
#' @param debug TRUE/FALSE, whether to open the temporary file. NULL=getOption('debug') (see \code{\link{ez.debug}}), if this is not set, only in an interactive session.
#' Ignored with path
#' @param overview TRUE=all three sheets, FALSE=only the data
#' @param label only for overview=FALSE: TRUE shows value labels instead of codes, see \code{\link{ez.2label}}
#' @return a list, invisibly: $row, $col, $dat (the three sheets, only $dat for overview=FALSE), $pth (path of the file)
#' @note A trick: after View=function(x, ...) ez.vx(x, overview=FALSE), a click on a data frame in RStudio opens it in Excel
#' @examples
#' \dontrun{
#' ez.vx(iris)
#' ez.vx(iris, overview=FALSE)
#' ez.vx(iris, path="overview.xlsx")
#' }
#' @seealso \code{\link{ez.vi}} for the console and a list of the ez.v functions, \code{\link{ez.savex}}
#' @export
ez.vx = function(df, temp=NULL, id=NULL, path=NULL, width=300, incomparables=FALSE, debug=NULL, overview=TRUE, label=TRUE){
    # if temped and not debug, just jump out of the function to save time
    temped = is.null(path)
    if (temped && !.debug.on(debug)) return(invisible(NULL))

    # id string to tell user which col used as id
    idString = if (is.null(id)) 'rowname' else id
    if (temped) {
        path = .temp.xlsx(if (!is.null(temp)) temp else if (overview) paste0('View_ID_',idString) else 'Data')
        on.exit(unlink(path))
    }
    sheets = if (overview) .overview(df,id,idString,width,incomparables)
    sheets$dat = if (label && !overview) ez.2label(df,print2scr=FALSE) else df

    ez.savexlist(sheets,path=path,filter = TRUE,row.names = FALSE, col.names = TRUE)
    if (temped) .show.xlsx(path)
    return(invisible(c(sheets,list('pth'=path))))
}

# the sheets row and col of ez.vx
.overview = function(df, id, idString, width, incomparables) {
    .stop.duplicated.cols(df)
    # number of the group of duplicates, NA if not duplicated
    groups = function(x, dim=1) {
        result = ez.duplicated(x,vecgroup=TRUE,incomparables=incomparables,dim=dim)
        ifelse(result==0, NA_real_, result)
    }

    # row summary
    rowname = ez.num(rownames(df))
    idname = if (is.null(id)) rowname else df[,id]
    rows = data.frame(rowname=rowname, id=idname, duplicated_id=groups(idname),
                      # check duplicated row except the idname column
                      duplicated_content_except_id=groups(df[setdiff(colnames(df),id)]),
                      ncol=ncol(df), missing=rowSums(is.na(df)))
    rows = dplyr::mutate(rows,missing_rate=missing/ncol,nonmissing=ncol-missing,nonmissing_rate=nonmissing/ncol)
    names(rows)[names(rows)=='id'] = paste0('id_',idString)

    # col summary
    freqs = lapply(df, .freqtable)
    text = function(...) toString(paste0(...),width=width)
    cols = dplyr::bind_rows(lapply(colnames(df), function(var) {
        v = df[[var]]; freq = freqs[[var]]
        data.frame(variable=var,
            counts_levels_view1=text('(',paste(freq$text,collapse=', '),') : (',paste(freq$n,collapse=', '),')'),
            counts_levels_view2=text(paste0('(',freq$text,': ',freq$n,')',collapse=', ')),
            class=text(toString(class(v))),  # could have multiple classes
            is_all_numeric_like=all(is.numericlike(v)),
            nrow=length(v), missing=sum(is.na(v)), unique_including_na=length(unique(v)),
            .number.summary(v))
    }))
    cols = dplyr::mutate(cols,duplicated_varname=groups(colnames(df)),duplicated_content=groups(df,dim=2),
        missing_rate=missing/nrow,nonmissing=nrow-missing,nonmissing_rate=nonmissing/nrow)
    # So only retrieve exisiting cols in current df
    # labels=attr(df,'variable.labels') # only work for foreign package: 'variable.labels'
    # in case of 'variable.labels', it contains all varialbes' labels,
    # even some of them are not in the current df due to variable selection, eg, select()
    # if no labels at all, NULL; otherwise a string vector
    labels = ez.labelvar(df)
    if (length(labels)==nrow(cols)) cols$varlbl = unname(labels)
    # add col number in excel style
    cols$excelcol = unname(ez.xlcolconv(seq_len(nrow(cols))))
    # no factors in the data frame!
    uniques = unique(unlist(lapply(freqs, function(freq) as.character(freq$value))))
    counts = unlist(lapply(freqs, `[[`, 'n'))
    cols = dplyr::add_row(cols,variable='Total',counts_levels_view1=text(paste(uniques,collapse=', ')),
                          counts_levels_view2=text(paste(range(counts),collapse=', ')))
    if (!is.null(cols$varlbl)) cols$varlbl[nrow(cols)] = ''
    cols = cols[intersect(c('excelcol','variable','counts_levels_view1','counts_levels_view2','varlbl','class','is_all_numeric_like',
        'duplicated_varname','duplicated_content','nrow','missing','missing_rate','nonmissing','nonmissing_rate','unique_including_na',
        'mean','sd','min','max','sum'), names(cols))]

    list('row'=rows,'col'=cols)
}

#' write a vector as text with quotes and commas, to copy into code
#' @param x a vector
#' @param printn only the first n and last n elements. Inf=all
#' @param order 'as'=as it is, 'az' or 'za'=sorted
#' @param quote whether to put quotes around each element. NULL=only if x is not numeric or logical. NA never gets quotes
#' @param print2scr print how many elements there are
#' @return the text
#' @examples
#' ez.vv(c("a","b"))            # 'a', 'b'
#' ez.vv(1:20, printn=3)        # 1, 2, 3,..................,18, 19, 20
#' ez.vv(names(iris), order='az')
#' @seealso \code{\link{ez.vc}} with c() around it, \code{\link{ez.quoted}}
#' @export
ez.vv = function(x,printn=Inf,order='as',quote=NULL,print2scr=FALSE){
    if(is.null(quote)) {quote = !is.numeric(x) && !is.logical(x)}

    if (2*printn >= length(x)) {printn=NULL}

    if (order=='az') {x=sort(x,decreasing=FALSE,na.last=TRUE)}
    if (order=='za') {x=sort(x,decreasing=TRUE,na.last=TRUE)}

    # as R code: a quote within the text gets a backslash, and NA no quotes
    if (quote) x = encodeString(as.character(x),quote="'")
    if (is.null(printn)){
        printout=noquote(paste0(x,collapse = ", "))
    } else {
        header = noquote(paste0(x[1:printn],collapse = ", "))
        tailer = noquote(paste0(x[(length(x)-printn+1):length(x)],collapse = ", "))
        printout = noquote(paste(header,tailer,sep=",..................,"))
    }
    if (print2scr) {
        cat(sprintf("Total elements: %d\n",length(x)))
    }
    return(printout)
}

#' write a vector as text with c() around it, to copy or to put into code
#' @param x a vector
#' @param ... passed to \code{\link{ez.vv}}: printn, quote, order
#' @return the text
#' @examples
#' ez.vc(c("a","b"))        # "c('a', 'b')"
#' cols = c("mpg","wt")
#' ez.eval(sprintf("colMeans(mtcars[%s])", ez.vc(cols)))
#' @seealso \code{\link{ez.vv}}, \code{\link{ez.esp}}
#' @export
ez.vc = function(x,...){
    return(sprintf("c(%s)",ez.vv(x,...)))
}

#' overview of a data frame or a vector in the console: size, types, values, missing values
#' @details The four ways to look at data:
#' \tabular{lll}{
#'  \code{ez.vi(d)} \tab view \strong{i}nformation \tab overview in the console, this page\cr
#'  \code{\link{ez.vx}(d)} \tab view in E\strong{x}cel \tab the data and an overview of rows and columns\cr
#'  \code{\link{ez.vv}(x)} \tab view \strong{v}alues \tab \code{'a', 'b'} to copy into code\cr
#'  \code{\link{ez.vc}(x)} \tab view with \strong{c}() \tab \code{c('a', 'b')} to copy into code\cr
#' }
#' For a data frame: its first and last rows, column names, size, types, and number of missing values.
#' \cr For a vector: each value with its count, missing values, mean, SD, range, attributes. For numbers also plots: the values as they are and sorted,
#' histogram, boxplot, and what a Box-Cox transformation would do.
#' @param x a data frame, matrix, vector or list
#' @param printn only the first n and last n names or values. Inf=all
#' @param plot whether to plot a vector of numbers
#' @param ... not used
#' @return nothing
#' @examples
#' ez.vi(iris)
#' ez.vi(iris$Species)
#' ez.vi(iris$Sepal.Length, plot=FALSE)
#' @seealso \code{\link{ez.vx}} for Excel, with details of each column, \code{\link{ez.describe}}
#' @export
ez.vi = function(x,printn=35,plot=TRUE,...) {
    if (is.data.frame(x) | is.matrix(x)) {
        .vi.table(x,printn)
    } else if (is.list(x)) {
        for (l in names(x)) cat(sprintf('$%-25s\t%s\n',l,toString(class(x[[l]]))))
        cat(sprintf('List of %d\n',length(x)))
    } else {
        .vi.vector(x,printn)
        if (plot & is.numeric(x) & !all(is.na(x))) .vi.plot(x)
    }
    return(invisible(NULL))
}

# attributes with their lengths
.vi.attributes = function(v, skip) {
    attrs = attributes(v)
    attrs[skip] = NULL
    result = paste(names(attrs),lengths(attrs),sep=' @ ',collapse=', ')
    label = if (!is.data.frame(v)) ez.labelvar(v)
    if (!is.null(label)) result = paste(result,label,sep='\n')
    if (result=='') '@' else result
}

.vi.table = function(v, printn) {
    .stop.duplicated.cols(v)
    v.class = if (is.matrix(v)) 'matrix' else toString(class(v))
    v = data.frame(v, check.names=FALSE)

    # first and last ones
    ends = function(n, k) if (n>=2*k) c(1:k,(n-k+1):n) else seq_len(n)
    print(v[ends(nrow(v),2),ends(ncol(v),3),drop=FALSE])
    for (order in c('az','as')) {
        cat(sprintf('\n#col names, %s:\n',order))
        cat(ez.vv(colnames(v),print2scr=FALSE,printn=printn,order=order))
        cat('\n')
    }
    freq = table(unlist(lapply(v,class)))
    cat(sprintf('\nDim: %d x %d\t(#EmptyCols: %d\t#NA: %d)\n%s\n', nrow(v), ncol(v), sum(colSums(is.na(v))==nrow(v)), sum(is.na(v)), paste0('#',names(freq),': ',freq,collapse=', ')))
    cat(sprintf('\n%-25s\n',v.class))
    cat(sprintf('attributes: %s\n',.vi.attributes(v,c('row.names','names','class'))))
}

.vi.vector = function(v, printn) {
    n = length(v); missing = sum(is.na(v)); numbers = .number.summary(v)
    # count everything, not just is.factor(v) | is.character(v) | is.logical(v)
    freq = .freqtable(v)
    cat(sprintf('Counts/Levels (Incl NA): \n%s\n\n',toString(paste0(freq$text,': ',freq$n,collapse='\n'),width=printn*20)))
    for (order in c('as','az')) cat(sprintf("Uniques (Incl NA, %s): \n%s\n\n", order, ez.vv(unique(v),print2scr=FALSE,printn=printn,order=order)))
    cat(sprintf('#Unique (Incl NA): %d\t#NA: %d (%.0f%%)\t#Non-NA: %d\t#Total: %d\n', length(unique(v)), missing, missing*100/n, n-missing, n))
    if (!is.na(numbers$mean)) cat(do.call(sprintf, c('M = %.2f\tSD = %.2f\tRange = (%.2f,%.2f)\tSum = %.2f\n',numbers)))
    cat(sprintf('\n%-25s\n',paste0(if (!is.null(names(v))) 'Named ',toString(class(v)))))
    cat(sprintf('attributes: %s\n',.vi.attributes(v,c('levels','names','class'))))
}

.vi.plot = function(v) {
    opar = par(mfrow=c(3, 2), oma=c(0,0,0,0), mar = c(2,2,0.5,0.5))
    on.exit(par(opar))
    mean.line = function(...) abline(..., col="#E69F00", lty=3, lwd=2)
    for (values in list(v,sort(v))) {
        plot(values, type='b', pch=20, col='#56B4E9')
        mean.line(h=mean(v,na.rm=TRUE))
    }
    .hist.mean(v)
    boxplot(v,col='#56B4E9',horizontal=TRUE)
    mean.line(v=mean(v,na.rm=TRUE))

    tryCatch({
        bc = .boxcox(v)
        cat(bc$text)
        bc$draw()
        .hist.mean(bc$power(bc$lambda))
    }, error=function(e){
        ez.pprint('boxcox transformation could not be performed.','red')
        ez.pprint('Please use ez.boxcox for more robust transformation.','red')
    })
}

.hist.mean = function(v) {
    hist(v, col='#56B4E9',main=NULL,xlab=NULL)
    abline(v = mean(v,na.rm=TRUE), col = "#E69F00", lty = 3, lwd = 2)
}

#' boxplot with violins, all data points, means and n, for each group
#' @param df data frame in long format
#' @param cmd "y", "y~x", "y~x|z", "y~x|z,a", where y is continuous, x, z, a are discrete. z and a make separate panels. See \link{ez.cmd}
#' @param violin whether to draw the violins
#' @param colors colors of the groups, see \code{\link{ez.palette}}
#' @param n.size font size of n, 0 to hide
#' @param m.size font size of the means, 0 to hide
#' @param alpha transparency of the boxes, 0-1
#' @param facet arrangement of the panels, one of 'cols', 'rows', 'wrap'
#' @inheritParams ez.barplot
#' @return a ggplot object. With "y~x", the title has the p value of a one-way anova
#' @examples
#' ez.violinplot(iris, "Sepal.Length~Species")
#' @seealso \code{\link{ez.barplot}}, \code{\link{ez.hist}}
#' @export
ez.violinplot = function(df,cmd,violin=TRUE,colors=ez.palette('Zhu'),n.size=4.5,m.size=4.5,alpha=0.7,facet='cols',theme.apa=TRUE){
    v = .cmd(cmd, c("y","y~x","y~x|z","y~x|z,a"), df)
    vars = v$vars; y = sym(v$y)
    x = if (!is.null(v$x)) sym(v$x)
    panels = if (!is.null(v$a)) expr(facet_grid(!!sym(v$z) ~ !!sym(v$a))) else if (!is.null(v$z)) .plot.facet(facet, sym(v$z))
    mean.color = if (is.null(x)) 'darkred' else 'royalblue'
    title = if (!is.null(x) && is.null(v$z)) {
        d = ez.dropna(df, vars, print2scr=FALSE)
        # no p for a single group
        pvalue = tryCatch(.p.text(summary(aov(d[[v$y]] ~ factor(d[[v$x]])))[[1]][["Pr(>F)"]][[1]]), error=function(e) 'N.A.')
        expr(paste0('N = ', nrow(df), !!sprintf(', p = %s', pvalue)))
    } else {
        quote(paste0('N (nrow) = ', nrow(df)))
    }

    .plot(substitute(df), df, {
        df = ez.dropna(df, !!vars)
        !!(if (!is.null(x)) expr({df = ez.2factor(df, !!vars[-1])}))
        fun_length = function(x) data.frame(y=mean(x), label=paste0(length(x), ' (n)'))
        ggplot(df, aes(x=!!(if (is.null(x)) quote(factor('')) else x), y=!!y, fill=!!x)) +
            stat_boxplot(geom='errorbar', width=0.5) +
            !!(if (violin) quote(geom_violin())) +
            geom_boxplot(outlier.shape=NA, alpha=!!alpha) +
            geom_point(position=position_jitter(width=0.2, height=0), size=1) +
            stat_summary(fun=mean, color=!!mean.color, geom='point', shape=18, size=3) +
            stat_summary(fun.data=fun_length, color='grey', geom='text', position=position_nudge(x=-0.45), hjust=-0.1, size=!!n.size) +
            stat_summary(fun=mean, size=!!m.size, color=!!mean.color, geom='text', position=position_nudge(x=-0.45), hjust=1, aes(label=sprintf('%.2f (M)', after_stat(y))), alpha=1) +
            !!panels +
            coord_flip() +
            !!(if (!is.null(x)) expr(scale_fill_manual(values=!!colors))) +
            # hide x axis label if there is no x
            # http://stackoverflow.com/a/15720769/2292993
            labs(x=!!(if (is.null(x)) '')) +
            ggtitle(!!title) +
            theme(legend.position='none', axis.ticks.y=!!(if (is.null(x)) quote(element_blank())), axis.text.y=!!(if (is.null(x)) quote(element_blank()))) +
            !!(if (theme.apa) expr(theme_apa()))
    })
}
