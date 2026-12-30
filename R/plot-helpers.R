# how plot functions are written: .plot({}) and the pieces of code they share

# The plot functions are written as normal ggplot2/lattice code inside .plot({...}), which draws the plot and keeps the
# same code in pp$gghistory for the user to copy. In that code
#   !!value   puts in a value or a piece of code (an option of the user), as the code itself only sees df and Rez
#   NULL      leaves out: an argument, a layer or a line that is NULL is not used and not recorded
# The last line is the plot. name: how the caller named the data, from substitute(df)
.plot = function(name, df, code) {
    lines = .plot.lines(.plot.tidy(rlang::enexpr(code)))
    text = vapply(lines, .plot.text, '')
    text[length(text)] = paste('pp =', text[length(text)])
    # called from another function, name can be the data itself, which is not worth printing
    name = if (is.language(name)) deparse1(name) else 'df'

    # https://stackoverflow.com/a/25215323/2292993
    # show warnings as they occur, back to the old value at the end
    oldOpts = options(warn=1)
    on.exit(options(oldOpts))
    env = new.env(parent=topenv())
    env$df = df
    for (line in lines) pp = eval(line, env)
    pp$gghistory = paste(c(paste('df =', name), text, 'print(pp)'), collapse='\n')
    pp$df = df
    pp
}

.plot.tidy = function(e) {
    if (!is.call(e) || rlang::is_call(e, 'function')) return(e)
    args = lapply(as.list(e)[-1], .plot.tidy)
    unused = vapply(args, is.null, NA)
    if (rlang::is_call(e, '+') && any(unused)) return(if (!all(unused)) args[!unused][[1]])
    if (rlang::is_call(e, c('aes','labs','theme')) && all(unused)) return(NULL)
    rlang::call2(e[[1]], !!!args[!unused])
}

.plot.lines = function(e) {
    if (rlang::is_call(e, '{')) unlist(lapply(as.list(e)[-1], .plot.lines)) else list(e)
}

# a line for each layer
.plot.text = function(e) {
    if (rlang::is_call(e, '+', n=2)) return(paste0(.plot.text(e[[2]]), ' +\n    ', .plot.text(e[[3]])))
    paste(deparse(e, width.cutoff=100), collapse='\n')
}

# pieces of code that several plots share
# title: of the legend. It is shown if there is one, also with the default size of 0
.plot.legend = function(position, box, direction, size, title) {
    if (!is.null(title) && size[1]==0) size[1] = 10
    inside = is.numeric(position)
    expr(theme(
        legend.position = !!(if (inside) 'inside' else position),
        legend.position.inside = !!(if (inside) position),
        legend.background = !!(if (box) expr(element_rect(color='black'))),
        legend.direction = !!direction,
        legend.title = element_text(size=!!size[1], face='bold'),
        legend.key.size = unit(!!size[2], 'pt'),
        legend.text = element_text(size=!!size[2])
    ))
}

.plot.fill = function(color, colors) {
    if (color=='bw') expr(scale_fill_grey(start=0, end=0.8)) else expr(scale_fill_manual(values=!!colors))
}

.plot.facet = function(facet, var) {
    switch(facet, cols=expr(facet_grid(. ~ !!var)), rows=expr(facet_grid(!!var ~ .)), expr(facet_wrap(~ !!var)))
}

# groups stored as numbers, eg, 1 and 2, to factors: ggplot2 would treat them as a continuous scale. NULL if there are none
.plot.factors = function(df, cols) {
    cols = cols[vapply(df[cols], is.numeric, NA)]
    if (length(cols)) expr({df = ez.2factor(df, !!unname(cols))})
}

# mean and standard error of y for each combination of the groups
.plot.means = function(y, groups) expr({
    means = dplyr::group_by(df, !!!syms(groups)) %>%
        dplyr::summarise(avgAverage=mean(!!y), se=sd(!!y)/sqrt(dplyr::n()), .groups='drop')
})

# lower and upper end of the error bars
.plot.errors = function(direction) {
    list(min = if (direction %in% c('min','both')) quote(avgAverage-se) else quote(avgAverage),
         max = if (direction %in% c('max','both')) quote(avgAverage+se) else quote(avgAverage))
}

# p value as shown in plots, with 3 digits where 2 would hide on which side of .05 it is
.p.text = function(p) if (is.na(p)) 'NA' else sprintf(if (p<.001) '%.2e' else if (p<.01 || (p>=.045 && p<.055)) '%.3f' else '%.2f', p)

#' counts of each combination of vars, with percentage within the groups and the positions/texts of their labels, for the recorded code of plots
#' @param df a data frame
#' @param vars names of the columns to count
#' @param within names of the columns in which the percentages add up to 100
#' @keywords internal
#' @export
.count.pct = function(df, vars, within=NULL) {
    df %>% dplyr::count(!!!rlang::syms(vars)) %>% dplyr::group_by(!!!rlang::syms(within)) %>%
        dplyr::mutate(pct=n/sum(n),pct.pos=cumsum(n)-0.5*n,n.pos=cumsum(pct)-0.5*pct,
            pct.str=sprintf("%0.1f%%",pct*100),n.str=sprintf("(%d)",n),
            n.pct.str=sprintf("%d (%0.1f%%)",n,pct*100),pct.n.str=sprintf("%0.1f%% (%d)",pct*100,n))
}
