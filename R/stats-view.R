# overview of data: ez.vi, ez.vx, ez.vv, ez.describe, ez.mvi

# +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# stats
# +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
#' print out summary statistics about a data frame or other object, alias of \code{\link[Hmisc]{describe}}
#' @param x a data frame or a vector or sth else that can be converted into a data frame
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
    # ez.2label trick here, do not use the results from ez.labels.get. would be in the same order to freqtable
    labels = if (is.null(ez.labels.get(v))) '' else paste0('[',ez.2label(result$value),']')
    result$text = paste0(result$value, rep(labels,length.out=nrow(result)))
    result
}

# mean, sd, min, max, sum of a vector. NA if it is not numeric or has no values
.number.summary = function(v) {
    # converted to numeric, to convert back to date: ez.date(ori='R')
    numbers = if ((is.numeric(v) || inherits(v,'Date')) && !all(is.na(v))) as.numeric(v[!is.na(v)])
    result = if (is.null(numbers)) list(mean=NA,sd=NA,min=NA,max=NA,sum=NA) else
        list(mean=mean(numbers),sd=sd(numbers),min=min(numbers),max=max(numbers),sum=sum(numbers))
    # sum not defined for "Date" objects
    if (inherits(v,'Date')) result$sum = NA
    lapply(result, as.numeric)
}

#' view the overview of a data frame or similar object (like spss variable view, but with much more information)
#' @description vc (c(vv)), vi (view everything print out), vv (view format vector), vx (view excel), View (built-in).
#' @param df a data frame
#' @param temp when file is NULL, the name prefix for the temp excel file. If prefix not provided through this param, auto generate one
#' @param id a single col name in string or number (eg, 'age' or 3), that serves as (potentially unique) id, except which duplicated rows will be checked against. If NULL, rownames() will be auto used
#' @param file a file name, if NULL, a temp generated, will save more detailed variable information to an excel file
#' @param width controls if too many factor levels to print, eg 300. NULL=unlimited
#' @param incomparables passed to \code{\link{ez.duplicated}}
#' @param debug TRUE/FALSE, whether to create and open a temp file, see note
#' @param ... not used
#' @return a list $row, $col, $dat (input data frame), $pth (file path)
#' @note when file=NULL (which stores to a temp file), debug=NULL, use getOption('debug'), if not set up it is TRUE in an interactive session only
#' \cr when file=NULL, debug provided, overwrites getOption('debug')
#' \cr when file provided, any debug is ignored
#' \cr Bottom line: file > param debug > option debug
#' \cr Updated: as of Thu, Nov 30 2017, not any more a wrapper of \code{\link[sjPlot]{view_df}}; can make the html bigger by openning in internet browser
#' @export
ez.vx = function(df, temp=NULL, id=NULL, file=NULL, width=300, incomparables=FALSE, debug=NULL, ...){
    # if temped and not debug, just jump out of the function to save time
    temped = is.null(file)
    if (temped && !.debug.on(debug)) return(invisible(NULL))
    .stop.duplicated.cols(df)

    # id string to tell user which col used as id
    idString = if (is.null(id)) 'rowname' else id
    if (temped) {
        file = .temp.xlsx(if (is.null(temp)) paste0('View_ID_',idString) else temp)
        on.exit(unlink(file))
    }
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
    rows = ez.rncol(rows,c('id'=paste0('id_',idString)))

    # col summary
    freqs = lapply(df, .freqtable)
    text = function(...) toString(paste0(...),width=width)
    cols = dplyr::bind_rows(lapply(colnames(df), function(var) {
        v = df[[var]]; freq = freqs[[var]]
        data.frame(variable=var,
            counts_levels_view1=text('(',paste(freq$text,collapse=', '),') : (',paste(freq$n,collapse=', '),')'),
            counts_levels_view2=text(paste0('(',freq$text,': ',freq$n,')',collapse=', ')),
            class=text(toString(class(v))),  # could have multiple classes
            is_all_numeric_like=all(ez.is.numeric.like(v)),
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
    labels = ez.label.get(df,colnames(df))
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

    ez.savexlist(list('row'=rows,'col'=cols,'dat'=df),file=file,filter = TRUE,row.names = FALSE, col.names = TRUE)
    if (temped) .show.xlsx(file)
    return(invisible(list('row'=rows,'col'=cols,'dat'=df,'pth'=file)))
}

#' view df in excel (saved to a temp file, auto delete the temp file)
#' @param df a data frame
#' @param temp when file is NULL, the name prefix for the temp excel file. If prefix not provided through this param, auto generate one
#' @param debug TRUE/FALSE, whether to open the file, see note
#' @param label T/F. call ez.2label()
#' @return nothing
#' @note when debug provided, overwrites getOption('debug'). A trick to use: let View=ez.xl, then you can use GUI to click.
#' @export
ez.xl = function(df,temp=NULL,debug=NULL,label=TRUE) {
    if (!.debug.on(debug)) return(invisible(NULL))
    file = .temp.xlsx(if (is.null(temp)) 'Data' else temp)
    on.exit(unlink(file))
    if (label) df = ez.2label(df)
    ez.savexlist(list("Sheet1"=df),file=file,filter = TRUE,row.names = FALSE, col.names = TRUE)
    .show.xlsx(file)
    return(invisible(NULL))
}

#' format a vector for easy manual copy/processing
#' @description vc (c(vv)), vi (view everything print out), vv (view format vector), vx (view excel), View (built-in).
#' @param x a vector
#' @param printn print first n and last n (useful for loooong vector). If 2n >= total length, print all. Inf=all
#' @param order vector order for printing out, 'as','az','za'
#' @param quote TRUE/FALSE, whether add a quote around each element (switch for string or number). NULL = auto (F for numeric, T otherwise)
#' @param print2scr print the result
#' @return the printout.
#' \cr By default in R when you type a variable name, you get [1] "rs171440fwd" "rs1800497fwd"
#' \cr now with this function you get 'rs171440fwd','rs1800497fwd','rs180043'
#' @seealso \code{\link{ez.print}} \code{\link{ez.pprint}}
#' @export
ez.vv = function(x,printn=Inf,order='as',quote=NULL,print2scr=FALSE){
    if(is.null(quote)) {quote = if (is.numeric(x)) FALSE else TRUE}

    if (2*printn >= length(x)) {printn=NULL}

    if (order=='az') {x=sort(x,decreasing=FALSE,na.last=TRUE)}
    if (order=='za') {x=sort(x,decreasing=TRUE,na.last=TRUE)}

    if (quote) {
        if (is.null(printn)){
            printout=noquote(paste0("'",noquote(paste0(x,collapse = "', '")),"'"))
        } else {
            header = noquote(paste0("'",noquote(paste0(x[1:printn],collapse = "', '")),"'"))
            tailer = noquote(paste0("'",noquote(paste0(x[(length(x)-printn+1):length(x)],collapse = "', '")),"'"))
            printout = noquote(paste(header,tailer,sep=",..................,"))
        }
    } else {
        if (is.null(printn)){
            printout=noquote(paste0(x,collapse = ", "))
        } else {
            header = noquote(paste0(x[1:printn],collapse = ", "))
            tailer = noquote(paste0(x[(length(x)-printn+1):length(x)],collapse = ", "))
            printout = noquote(paste(header,tailer,sep=",..................,"))
        }
    }
    if (print2scr) {
        cat(sprintf("Total elements: %d\n",length(x)))
    }
    return(printout)
}

#' format a vector for constructing a sprintf command
#' @description vc (c(vv)), vi (view everything print out), vv (view format vector), vx (view excel), View (built-in).
#' @param x a vector
#' @param ... passed to \code{\link{ez.vv}}: printn, quote, order
#' @return string
#' @examples
#' \dontrun{
#' # sprintf("c(%s)",ez.vv(x,...)).
#' # ez.sprintf('model = "|model|", type = |ez.vc(type)|')
#' # use | to replace with brace for documentation purpose,
#' # because of weird error of roxygen "mismatched braces or quotes"
#' }
#' @export
ez.vc = function(x,...){
    return(sprintf("c(%s)",ez.vv(x,...)))
}

#' print sorted uniques of a df col or a vector (NA last) and other information
#' @description vc (c(vv)), vi (view everything print out), vv (view format vector), vx (view excel), View (built-in).
#' @param x a vector, a data frame or a list
#' @param printn print first n and last n (useful for loooong vector). If 2n >= total length, print all. Inf=all
#' @param plot plot single vector (call generic/default \code{\link[graphics]{plot}})
#' @param ... not used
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
    label = if (!is.data.frame(v)) ez.getlabel(v)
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
    for (order in c('as','az')) cat(sprintf("Uniques (Incl NA, NA might be printed as 'NA', %s): \n%s\n\n", order, ez.vv(unique(v),print2scr=FALSE,printn=printn,order=order)))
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

#' generic plot a customized boxplot with jittered stripplot, violin, and mean
#' @param df data frame in long format
#' @param cmd like "y", "y|x", "y|x z", "y|x z a" where y is continous, x z a are discrete
#' @param violin plot violin or not
#' @param n.size font size of stat n, 0 to hide
#' @param m.size font size of stat M, 0 to hide
#' @param alpha transparency of the violins, 0-1
#' @param facet  one of 'cols', 'rows', 'wrap'
#' @inheritParams ez.barplot
#' @return a ggplot object (+theme_apa() to get apa format plot)
#' @export
ez.mvi = function(df,cmd,violin=TRUE,colors=ez.palette('Zhu'),n.size=4.5,m.size=4.5,alpha=0.7,facet='cols',theme.apa=TRUE){
    # y, y|x, y|x z, y|x z a
    vars = .plot.vars(cmd,1:4)
    y = sym(vars[1])
    x = if (length(vars)>1) sym(vars[2])
    panels = switch(length(vars), NULL, NULL, .plot.facet(facet, sym(vars[3])), expr(facet_grid(!!sym(vars[3]) ~ !!sym(vars[4]))))
    mean.color = if (is.null(x)) 'darkred' else 'royalblue'
    title = if (length(vars)==2) {
        d = ez.dropna(df, vars, print2scr=FALSE)
        pvalue = summary(aov(d[[vars[1]]] ~ factor(d[[vars[2]]])))[[1]][["Pr(>F)"]][[1]]
        expr(paste0('N = ', nrow(df), !!sprintf(', p = %s', .p.text(pvalue))))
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
            stat_summary(fun.data=fun_length, color='grey', geom='text', vjust=8, hjust=-0.1, size=!!n.size) +
            stat_summary(fun=mean, size=!!m.size, color=!!mean.color, geom='text', vjust=8, hjust=1, aes(label=sprintf('%.2f (M)', after_stat(y))), alpha=1) +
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
