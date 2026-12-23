# bar, line, xy, heat map, correlation map, radar, missing values, count, pie, histogram

#' print out a ggplot object's history, cat(pp$gghistory)
#' @param pp a ggplot object made by ezR
#' @export
gghistory = function(pp){
  cat(pp$gghistory)
  print(pp)
  return(invisible(pp$gghistory))
}

#' pass through a ggplot object, see examples
#' @param pp a ggplot object
#' @note Assuming pp has $df (preferred to $data), or $data. Make sure $df/$data is what you intend to plot
#' @examples
#' df %>% ggplot1() %>% ggpass() %>% ggplot2()
#' #however, if "+" is used in ggplot, use the following format
#' df %>% {ggplot1(.,)+xlab('')} %>% ggpass() %>% {ggplot2(.,)+ylab('')}
#' @export
ggpass = function(pp){
    if ('ggplot' %in% class(pp)) {
        df=if (is.null(pp[['df']])) pp[['data']] else pp[['df']]
        print(pp)
        return(df)
    }
}

#' barplot with ggplot
#' @param df data frame in long format (but be careful that standard error might be inaccurate depending on grouping in the long format)
#' \cr         if it is already summary data, use mutate(tidyr::uncount(counter), value = 1) to turn into long format
#' @param cmd like "y|x, y|x z, y|x z a", where y (axis) is continous, x (axis) z/a (legend) are discrete; during plot x z a ->x za(combined)
#' \cr or "y|x+covar1+covar2+..." (currently only supports anovas1b with/without covar)
#' @param color  "bw" or "color"  black/white or colorblind-friendly color
#' @param colors colors of the groups
#' @param bar.gap  the gap between bars
#' @param bar.width  the width of bar itself
#' @param error.size  the thickness of error bar (vertical and horizontal lines)
#' @param error.gap  the location of errorbar, should be equal to bar.width(?)
#' @param error.width the width of error bar (horizontal lines), could be 0 to show only vertical lines
#' @param error.direction  "both", "max", "min"
#' @param ylimits  or ylim, e.g.,c(0,0.5). ylimits does not require ybreaks set
#' @param ybreaks  e.g.,seq(0,0.5,by=0.1). ybreaks requires ylimits set
#' @param ylab  y label NULL
#' @param xlab  x label NULL
#' @param zlab  z/a/fill/legend label, only applicable when there is z provided NULL
#' @param legend.position  legend position 'top', 'bottom', 'left', 'right', 'none', c(x,y,two-element numeric vector)
#' \cr         c(0,0) corresponds to the "bottom left" and c(1,1) corresponds to the "top right" position.
#' \cr         if no z/a (legend) provided, auto force to 'none'
#' @param legend.direction  horizontal or vertical
#' @param legend.box  box of legend, T or F
#' @param legend.size c(0,10) the first number 0 controls the legend title, 0=hide; the second number controls legend.key.size, legend.text
#' @param xangle  angle of x text 0
#' @param vjust  vjust of x text NULL
#' @param hjust  hjust of x text NULL
#' @param print2scr print the statistics (in APA format)
#' @param point add the data points
#' @param point.jitter how much the points are spread horizontally
#' @param point.size size of the points
#' @param point.alpha transparency of the points, 0-1
#' @param point.color color of the points
#' @param theme.apa apply \code{\link{theme_apa}}
#' @param reorder T/F whether to reorder x by the group means (raw means if no covar, adjusted means if covar)
#' @param reorder.direction 'az' or 'za'
#' @param signif  add signif to the plot (only works for anovas1b with/without covar)
#' @param prefix -1 (****,***,**,*,ns); 0 (< .0001, < .001, .003, .2); 1 (< .0001, < .001, = .003, = .02); 2 (p < .0001, < .001, p = .003, p = .02)
#' @param pe affects only p < .0001 or < .001. if T, would be sth like 3.14e-04; otherwise < .0001 or < .001
#' @param showns if T, show ns or .2; F, only display significant ones
#' @param comparisons A list of length-2 vectors. The entries in the vector are
#'   either the names of 2 values on the x-axis or the 2 integers that
#'   correspond to the index of the columns of interest. if NULL, permute all combinations.
#'   e.g., comparisons = list(c("compact", "pickup"), c("subcompact", "suv"))
#' @param annotations character vector with alternative annotations. if NULL, auto compute
#'   annotations = c("First", "Second"), formatC(0.92, digits=1)
#' @param map_signif_level NOT WORKING (because I manually pass in annotations?)--Use prefix=-1,
#'   Boolean value, if the p-value are directly written as
#'   annotation or asterisks are used instead. Alternatively one can provide a
#'   named numeric vector to create custom mappings from p-values to annotation:
#'   For example: `c("***"=0.001, "**"=0.01, "*"=0.05)`.
#'   Alternatively, one can provide a function that takes a numeric argument
#'   (the p-value) and returns a string.
#'   map_signif_level = function(p) sprintf("p = \%.2g", p)
#' @param y_position numeric vector with the y positions of the brackets
#' @param xmin,xmax numeric vector with the positions of the left and right
#'   sides of the brackets, respectively
#' @param margin_top controls distance between the bar and the line. numeric vector how much higher that the maximum value that
#'   bars start as fraction of total height
#' @param step_increase numeric vector with the increase in fraction of total
#'   height for every additional comparison to minimize overlap.
#' @param extend_line Numeric that allows to shorten (negative values) or extend
#'   (positive value) the horizontal line between groups for each comparison;
#'   defaults to 0.
#'   bar goes down to indicate the precise column
#' @param tip_length numeric vector with the fraction of total height that the
#' @param size change the thickness of the lines of the bracket
#' @param textsize change the size of the text
#' @param family change the font used for the text
#' @param vjust2 move the text up or down relative to the bracket (+down,-up)
#' @param parse If `TRUE`, the labels will be parsed into expressions and
#'   displayed as described in `?plotmath`.
#' @param manual Boolean flag that indicates that the parameters are provided
#'   with a data.frame. This option is necessary if one wants to plot different
#'   annotations per facet.
#' @param orientation The orientation of the layer. The default ('NA')
#' automatically determines the orientation from the aesthetic mapping.
#' In the rare event that this fails it can be given explicitly by setting
#' 'orientation' to either "x" or "y"
#' @param na.rm If `FALSE`, removes missing values with
#'    a warning.  If `TRUE` silently removes missing values.
#' @param ...  additional params to \code{\link[ggsignif]{geom_signif}}
#' @return a ggplot object (+theme_apa() to get apa format plot), +scale_y_continuous(limits=c(-5,8),breaks=seq(-5,8,by=2),oob=scales::rescale_none)
#' \cr see http://stackoverflow.com/a/31437048/2292993 for discussion
#' @export
ez.barplot = function(df,cmd,color='color',colors=ez.palette("Zhu"),bar.gap=0.7,bar.width=0.7,error.size=0.7,error.gap=0.7,error.width=0.3,error.direction='both',ylimits=NULL,ybreaks=NULL,ylab=NULL,xlab=NULL,zlab=NULL,legend.position='top',legend.direction="horizontal",legend.box=TRUE,legend.size=c(0,10),xangle=0,vjust=NULL,hjust=NULL,print2scr=TRUE,
    point=FALSE,point.jitter=0.15,point.size=1.5,point.alpha=1,point.color='grey55',theme.apa=TRUE,
    reorder=FALSE,reorder.direction='az',
    signif=TRUE,prefix=-1,pe=TRUE,showns=FALSE,comparisons=NULL,annotations=NULL,map_signif_level=FALSE,y_position=NULL,xmin=NULL,xmax=NULL,margin_top=0.1,step_increase=0.5,extend_line=0,tip_length=0.15,size=0.5,textsize=3.88,family="",vjust2=0.4,parse=FALSE,manual=FALSE,orientation=NA,na.rm=TRUE,...) {
    data = substitute(df)    # before df is changed
    several = grepl('[\\w\\.]+\\s+[\\w\\.]',cmd,perl=TRUE)    # y|x z, y|x z a
    signif = signif & !several

    ordered = NULL
    if (reorder) {
        xxx =stringr::str_match(cmd,"[~\\| ]+([^\\+ ]+)[\\+ ]*")[1,2]
        res = ez.anovas1b(df,cmd,report=FALSE,view=FALSE,plot=FALSE,error=TRUE)
        # "L1\t2.68\tL2\t2.88\tL3\t1.66"
        means = strsplit(res$means,'\\t')[[1]]
        # https://stackoverflow.com/a/13462110/2292993
        clvl = means[c(TRUE,FALSE)]; cmean = ez.num(means[c(FALSE,TRUE)])
        clvl = clvl[order(cmean, decreasing=reorder.direction!='az')]
        df = ez.factorder(df,xxx,ord=clvl)
        ordered = expr({df = ez.factorder(df, !!xxx, ord=!!clvl)})
    }

    brackets = NULL
    if (signif) {
        res = ez.anovas1b(df,cmd,report=FALSE,view=FALSE,plot=FALSE,error=TRUE,prefix=prefix,pe=pe)
        ## "(L2 - L1) p = .95; (L3 - L1) p < .001; (L3 - L2) p = 1.00; "
        # if (is.null(annotations)) {annotations = stringr::str_extract_all(res$posthoc_tukey,'p [=\\<] \\d*\\.\\d+')[[1]]}
        # (Join website/promote organization - Promiting an even) 8.90e-04; (Selling a product - Donation appeal) .78;
        lvls = stringr::str_match_all(res$posthoc_tukey,'\\((.+?) - (.+?)\\) ')[[1]][,2:3,drop=FALSE]
        if (is.null(comparisons)) {comparisons=list();for (r in 1:nrow(lvls)){comparisons[[r]]=lvls[r,1:2]}}
        if (is.null(annotations)) {
            # handle different prefix situations
            annotations = stringr::str_match_all(res$posthoc_tukey,'\\) ([p ns\\<\\*e\\+\\-\\d\\.]+?);')[[1]][,2]
            if (!showns) {
                # re-calculate p values to remove non-siginificant ones
                res = ez.anovas1b(df,cmd,report=FALSE,view=FALSE,plot=FALSE,error=TRUE,prefix=9,pe=TRUE)
                # should have only p values in numbers or scientific notations (+ for 0.00e+00)
                annotations2 = stringr::str_match_all(res$posthoc_tukey,'\\) ([e\\+\\-\\d\\.]+?);')[[1]][,2]
                annotations2 = ez.num(annotations2,force=TRUE)
                annotations[annotations2>.05]=NA
            }
        }
        # ggsignif::geom_signif: when comparisons are passed, test is ignored
        brackets = expr(ggsignif::geom_signif(comparisons=!!comparisons, annotations=!!annotations, map_signif_level=!!map_signif_level, y_position=!!y_position, xmin=!!xmin, xmax=!!xmax, margin_top=!!margin_top, step_increase=!!step_increase, extend_line=!!extend_line, tip_length=!!tip_length, size=!!size, textsize=!!textsize, family=!!family, vjust=!!vjust2, parse=!!parse, manual=!!manual, orientation=!!orientation, na.rm=!!na.rm, !!!list(...)))
    }

    if (print2scr & !several) {ez.anovas1b(df,cmd,report=TRUE,view=FALSE,plot=FALSE,error=TRUE)}

    # y|x, y|x z, y|x z a, or y|x+covar1+covar2 (ancova)
    ancova = grepl('+',cmd,fixed=TRUE)
    vars = if (ancova) .plot.vars(cmd,3:99,'[~|+ ]+') else .plot.vars(cmd,2:4)
    y = sym(vars[1]); x = sym(vars[2])
    if (ancova) {
        if (point) ez.pprint('Attention: Point values are not adjusted! Mean (SE) are.','red')
        predictors = Reduce(function(a,b) expr(!!a + !!b), syms(vars[-1]))
        means = expr({
            df = ez.2factor(df, !!vars[2])
            means = aov(!!y ~ !!predictors, data=df) %>% effects::effect(!!vars[2], .) %>% data.frame() %>%
                ez.rncol(c('fit'='avgAverage')) %>% ez.factorder(!!vars[2], ord='as')
        })
    } else {
        means = expr({
            means = dplyr::group_by(df, !!!syms(vars[-1])) %>%
                dplyr::summarise(avgAverage=mean(!!y), se=sd(!!y)/sqrt(dplyr::n()), .groups='drop')
        })
    }
    single = ancova || length(vars)==2
    fill = if (single) x else if (length(vars)==3) sym(vars[3]) else quote(zzaa)
    combined = if (!ancova && length(vars)==4) expr({
        means = tidyr::unite(means, zzaa, !!vars[3:4]) %>% ez.2factor('zzaa')
    })
    if (!is.null(zlab) && legend.size[1]==0) legend.size[1] = 10    # change default legend title size 0
    errors = .plot.errors(error.direction)

    .plot(data, df, {
        !!ordered
        df = ez.dropna(df, !!vars)
        !!means
        !!combined
        # The width in geom_bar controls the bar width in relation to the x-axis
        # while the width in position_dodge control the width of the space given to both bars also in relation to the x-axis.
        # color = outline color of bar
        ggplot(means, aes(x=!!x, y=avgAverage, fill=!!fill)) +
            geom_bar(position=position_dodge(width=!!bar.gap), stat='identity', width=!!bar.width, color='black') +
            !!.plot.fill(color, colors) +
            geom_errorbar(aes(ymin=!!errors$min, ymax=!!errors$max), linewidth=!!error.size, width=!!error.width, position=position_dodge(width=!!error.gap)) +
            labs(x=!!xlab, y=!!(if (is.null(ylab)) vars[1] else ylab), fill=!!(if (!single) zlab)) +
            !!(if (point && single) expr(geom_point(aes(x=!!x, y=!!y), data=df, position=position_jitter(width=!!point.jitter, height=0), size=!!point.size, alpha=!!point.alpha, color=!!point.color))) +
            !!.plot.legend(if (single) 'none' else legend.position, legend.box, legend.direction, legend.size) +
            theme(axis.text.x=element_text(angle=!!xangle, vjust=!!vjust, hjust=!!hjust)) +
            !!(if (!is.null(ylimits)) expr(scale_y_continuous(limits=!!ylimits, breaks=!!ybreaks, oob=scales::rescale_none))) +
            !!brackets +
            !!(if (theme.apa) expr(theme_apa()))
    })
}

#' line plot with ggplot
#' @param cmd like "y|x, y|x z, y|x z a" where y (axis) is continous, x (axis) z/a (legend) are discrete, during plot x z a ->x z(za combined)
#' @param line.width  the thickness of line, only applicable when there is z provided
#' @param error.size  the thickness of error bar line
#' @param error.gap  the location of errorbar, should not be adjusted, 0 (parameter kept for reference)
#' @param error.width the width of the bar of error
#' @param error.direction  'both', 'max', 'min'
#' @inheritParams ez.barplot
#' @return a ggplot object (+theme_apa() to get apa format plot) , +scale_y_continuous(limits=c(-5,8),breaks=seq(-5,8,by=2),oob=scales::rescale_none)
#' \cr see http://stackoverflow.com/a/31437048/2292993 for discussion
#' @export
ez.lineplot = function(df,cmd,colors=ez.palette("Zhu"),line.width=0.7,error.size=0.7,error.gap=0,error.width=0.3,error.direction='both',ylab=NULL,xlab=NULL,zlab=NULL,legend.position='top',legend.direction="horizontal",legend.box=TRUE,legend.size=c(0,10),xangle=0,vjust=NULL,hjust=NULL,theme.apa=TRUE) {
    # y|x, y|x z, y|x z a
    vars = .plot.vars(cmd,2:4)
    y = sym(vars[1]); x = sym(vars[2])
    z = if (length(vars)>2) sym(vars[3])
    combined = if (length(vars)==4) expr({
        means = tidyr::unite(means, !!z, !!vars[3:4]) %>% ez.2factor(!!vars[3]) %>% ez.factorder(!!vars[3])
    })
    if (!is.null(zlab) && legend.size[1]==0) legend.size[1] = 10    # change default legend title size 0
    if (is.null(z)) {zlab = NULL; legend.position = 'none'}
    errors = .plot.errors(error.direction)

    .plot(substitute(df), df, {
        df = ez.dropna(df, !!vars)
        means = dplyr::group_by(df, !!!syms(vars[-1])) %>%
            dplyr::summarise(avgAverage=mean(!!y), se=sd(!!y)/sqrt(dplyr::n()), .groups='drop')
        !!combined
        ggplot(means, aes(x=!!x, y=avgAverage, group=!!(if (is.null(z)) 1 else z))) +
            geom_point(aes(shape=!!z, color=!!z)) +
            geom_line(aes(linetype=!!z, color=!!z), linewidth=!!line.width) +
            geom_errorbar(aes(ymin=!!errors$min, ymax=!!errors$max, linetype=!!z, color=!!z), linewidth=!!error.size, width=!!error.width, position=position_dodge(width=!!error.gap)) +
            !!(if (!is.null(z)) expr(scale_color_manual(values=!!colors))) +
            !!(if (!is.null(combined)) expr(scale_shape_manual(values=!!c(16,17,15,3,7,8,0:2,4:6,9:14)))) +
            labs(x=!!xlab, y=!!(if (is.null(ylab)) vars[1] else ylab), color=!!zlab, shape=!!zlab, linetype=!!zlab) +
            !!.plot.legend(legend.position, legend.box, legend.direction, legend.size) +
            theme(axis.text.x=element_text(angle=!!xangle, vjust=!!vjust, hjust=!!hjust)) +
            !!(if (theme.apa) expr(theme_apa()))
    })
}

#' mimic xyplot with ggplot (slightly horizontally jittered)
#' @param df data frame in long format
#' @param cmd like "y|x,g", "y|x z,g", or "y|x z a,g" where y is continous or discrete (e.g., dx), x z a are discrete, g is individual/grouping variable
#' \cr 'FinalMem|Attention, SubjectID'     'FinalMem|Attention Condition, SubjectID'
#' @param xangle  angle of x-axis text 0
#' @param vjust  vjust of x-axis text NULL. hjust and vjust are only defined between 0 and 1, 0 means left-justified, 1 means right-justified
#' @param hjust  hjust of x-axis text NULL
#' @param facet  one of 'cols', 'rows', 'wrap'
#' @inheritParams ez.barplot
#' @return a ggplot object (+theme_apa() to get apa format plot), +scale_y_continuous(limits=c(-5,8),breaks=seq(-5,8,by=2),oob=scales::rescale_none)
#' \cr see http://stackoverflow.com/a/31437048/2292993 for discussion
#' @export
ez.xyplot = function(df,cmd,ylab=NULL,xlab=NULL,xangle=0,vjust=NULL,hjust=NULL,facet='cols',theme.apa=TRUE){
    # y|x,g or y|x z,g or y|x z a,g
    vars = .plot.vars(cmd,3:5)
    y = sym(vars[1]); x = sym(vars[2]); g = sym(vars[length(vars)])
    panels = switch(length(vars)-2, NULL, .plot.facet(facet, sym(vars[3])), expr(facet_grid(!!sym(vars[4]) ~ !!sym(vars[3]))))

    .plot(substitute(df), df, {
        df = ez.dropna(df, !!vars)
        # jitter solution (horizontal only) see: http://stackoverflow.com/questions/39533456/
        pd = position_dodge(0.2)
        ggplot(df, aes(x=!!x, y=!!y, group=!!g)) +
            geom_point(position=pd, size=1) +
            geom_line(position=pd, aes(color=!!g)) +
            labs(x=!!xlab, y=!!ylab) +
            theme(axis.text.x=element_text(angle=!!xangle, vjust=!!vjust, hjust=!!hjust), legend.position='none') +
            !!panels +
            !!(if (theme.apa) expr(theme_apa()))
    })
}

#' plot a heatmap with values shown
#' @param df data frame in wide format, like a correlation matrix
#' @param id a column name as id, will be shown as x axis, quoted ""
#' @param show.values whether to show values in addition to color in the plot
#' @param remove.zero remove the leading 0 as in correlation, 0.02->.02 (0.00 becomes "<.01")
#' \cr only works when show.value=T
#' @param xangle the x axis label angle, default=270 (vertical), suggests 330 if label is not too long
#' @param colors low, middle, high
#' @param basesize base font size
#' @param xsize x axis label font relative size
#' @param ysize y axis label font relative size
#' @param legend.position "bottom", "top", "left", "right", "none"
#' @inheritParams ez.barplot
#' @return a ggplot object (+theme_apa() to get apa format plot)
#' @export
ez.heatmap = function(df, id, show.values=FALSE, remove.zero=TRUE, xangle=270, colors=c("blue", "white", "red"), basesize=9, xsize=1, ysize=1, legend.position="right",theme.apa=TRUE){
    .plot(substitute(df), df, {
        df = tidyr::gather(df, key, value, -!!sym(id), factor_key=TRUE)
        df[[!!id]] = factor(df[[!!id]], rev(unique(as.character(df[[!!id]]))))
        ggplot(df, aes(x=key, y=!!sym(id))) +
            geom_tile(aes(fill=value)) +
            scale_fill_gradient2(low=!!colors[1], mid=!!colors[2], high=!!colors[3]) +
            !!(if (show.values) expr(geom_text(aes(label=!!(if (remove.zero) expr(ezR:::.heatmap.text(value)) else quote(value)))))) +
            scale_x_discrete('', expand=c(0,0)) +
            scale_y_discrete('', expand=c(0,0)) +
            theme_grey(base_size=!!basesize) +
            theme(legend.position=!!legend.position, axis.ticks=element_blank(),
                axis.text.x=element_text(angle=!!xangle, size=rel(!!xsize), hjust=0), axis.text.y=element_text(size=rel(!!ysize))) +
            !!(if (theme.apa) expr(theme_apa()))
    })
}

# correlations with two digits, without leading 0: 0.05 -> .05, -0.05 -> -.05, 0.001 -> <.01
.heatmap.text = function(value) {
    text = sub('^(-?)0+', '\\1', as.character(round(value,2)))
    text[text==''] = '<.01'
    ifelse(is.na(value), '', text)
}

#' plot a correlation matrix map
#' @description a wrapper of \code{\link[corrplot]{corrplot}}; the correlation and p values are calculated with \code{\link[Hmisc]{rcorr}}, in which Missing values are deleted in pairs rather than deleting all rows of x having any missing variables
#' @param df data frame in wide format, should be all numeric
#' @param x cols in df, Both x y should be specified or be NULL. when specified, calculate correlation between cols x and cols y, get an asymmetric correlation matrix
#' @param y cols in df
#' @param cor.method "pearson" or "spearman", pairwise deletion for NA
#' @param sig.level sig.level. make it 1 to essentially ignore param insig
#' @param insig how to treat insig values, one of "pch"(show x, corrplot default),"p-value","blank", "n"(no change, as is)
#' @param type Character, "full" (default), "upper" or "lower", display full matrix, lower triangular or upper triangular matrix.
#' @param method "circle", "square", "ellipse", "number", "pie", "shade" and "color". The areas of circles or squares show the absolute value of corresponding correlation coefficients. "color" = same areas
#' @param tl.col color of text label
#' @param tl.cex size of text label (can still be increased to gain some margins for the map when tl.pos='n')
#' @param tl.pos 'n' for no text label. NULL=corrplot default=auto(??). Character or logical, position of text labels. If character, it must be one of "lt", "ld", "td", "d" or "n". "lt"(default if type=="full") means left and top, "ld"(default if type=="lower") means left and diagonal, "td"(default if type=="upper") means top and diagonal(near), "d" means diagonal, "n" means don't add textlabel.
#' @param tl.srt Numeric, for text label string rotation in degrees.
#' @param addgrid.col grid color. The color of the grid. If NA, don't add grid. If NULL the default value is chosen. The default value depends on method, if method is color or shade, the color of the grid is NA, that is, not draw grid; otherwise "grey".
#' @param addCoef.col Color of coefficients added on the graph (eg, 'black'). If NULL (default), add no coefficients.
#' @param diag Logical, whether display the correlation coefficients on the principal diagonal
#' @param order "original" for original order (default).
#' \cr "AOE" for the angular order of the eigenvectors.
#' \cr "FPC" for the first principal component order.
#' \cr "hclust" for the hierarchical clustering order.
#' \cr "alphabet" for alphabetical order.
#' @param col Vector, the color of glyphs. NULL=corrplot default. Jerry auto generates a default one if NULL.
#' @param ... see \code{\link[corrplot]{corrplot}} for more parameters
#' @return a list (r, p) r: a matrix representing the corrmap (p > sig.level, set to NA/blank), p: all raw p values
#' @export
ez.corrmap = function(df,x=NULL,y=NULL,cor.method="pearson",sig.level=0.05,insig="blank",type="lower",
                     method="ellipse",tl.col="black",tl.cex=0.4,tl.pos=NULL,tl.srt=45,
                     addgrid.col=rgb(1,1,1,.01),addCoef.col=NULL,diag=FALSE,
                     order=c("original", "AOE", "FPC", "hclust", "alphabet"),
                     col=NULL,...){
    # https://stackoverflow.com/a/25215323/2292993
    # call options(warn=1) to set the global warn (opt is alway global, even change inside a function) to 1, but returns the old value to oldWarn
    # finally on exit the function, set it back to old value
    oldOpts = options(warn=1)
    on.exit(options(oldOpts))

    if (is.null(col)){
        # col1 <- colorRampPalette(rev(c("#7F0000", "red", "#FF7F00", "yellow", "grey", "cyan",
        #                                "#007FFF", "blue", "#00007F")))
        # col=col1(100)

        cols = c(rev(RColorBrewer::brewer.pal(7, "Blues")), RColorBrewer::brewer.pal(7, "Reds"))
        col  = colorRampPalette(cols)(200)
    }

    if (is.null(x) && is.null(y)){
        corrmatrix = Hmisc::rcorr(.cor.matrix(df), type=cor.method)
        M = corrmatrix$r
        p.mat = corrmatrix$P
    } else {
        x = ez.selcol(df,x); y = ez.selcol(df,y)
        # alpha level of confidence intervals, ci=FALSE raise an error
        corrmatrix = psych::corr.test(.cor.matrix(df[,x,drop=FALSE]), .cor.matrix(df[,y,drop=FALSE]), use = "pairwise", method=cor.method, adjust="none", alpha=.05, ci=TRUE)
        M = corrmatrix$r
        p.mat = corrmatrix$p
    }


    # increase tl.cex a bit to gain some margins for the map when tl.pos='n'
    if (!is.null(tl.pos)) {if (tl.pos=='n' & tl.cex < 1) {tl.cex = 1.5}}
    # add grid is like a mask/cover over the map (??)
    corrplot::corrplot(M, method = method, p.mat = p.mat, sig.level = sig.level,  insig = insig,
                       tl.col = tl.col, tl.cex = tl.cex, tl.pos = tl.pos,
                       order = order,
                       col = col, addgrid.col = addgrid.col, type=type, tl.srt=tl.srt, addCoef.col=addCoef.col, diag=diag, ...)

    # both in the order of the columns, whatever the order in the plot
    M[which(p.mat > sig.level)] = NA
    return(invisible(list(r=M,p=p.mat)))
}

#' rescale a vector to 0-1
#' @param x a vector
#' @return if x is not numeric, return original x (unchanged)
#' @note step 1: if there is negative value, x - min(x); step 2: x/max(x)
#' @export
ez.rescale01 = function (x) {
    if (is.numeric(x)) {
        # rng <- range(x, na.rm = TRUE)
        # result = (x - rng[1])/(rng[2] - rng[1])

        # get rid of negative values
        if (min(x, na.rm=TRUE)<0) {x = x - min(x, na.rm=TRUE)}
        # scale all postive to max of 1
        if (max(x, na.rm=TRUE)!=0) {x = x/max(x, na.rm=TRUE)}
        result = x
    } else {
        result = x
    }
    return(result)
}

#' define a new coordinate system
#' @param theta variable mapped to the angle, "x" or "y"
#' @param start offset of the starting point from 12 o'clock in radians
#' @param direction 1, clockwise; -1, anticlockwise
#' @export
coord_radar = function (theta = "x", start = 0, direction = 1)
{
    theta = match.arg(theta, c("x", "y"))
    r = if (theta == "x")
        "y"
    else "x"
    ggproto("CordRadar", CoordPolar, theta = theta, r = r, start = start,
            direction = sign(direction),
            is_linear = function(coord) TRUE)
}

#' draw a radar plot
#' @description variables/axes arranged in the shape of a radar map, scales are rescaled to 0-1
#' \cr best works with multivariates
#' @param df a data frame with a single variable as factor and all othere variables being numeric
#' @param id column name as id in quotes ""
#' @param stats perform stats (with NA removed) grouped by id, "mean", "median", "sd", "var", "none"; if "none", assume df already has summary stats
#' @param line.width line width
#' @param xangle angle to show the variable names
#' @param text.size fontsize of variable names, if 0, no variable names shown
#' @param facet if F show each id level separately; if T show all levels in one plot
#' @param facet.text.size fontsize of id level names (only valid when facet=T)
#' @param color color for different id levels, if NULL, remain the same for different id levels
#' @param line.style linetype for different id levels, if NULL, remain the same for different id levels
#' @return a ggplot object (+theme_apa() to get apa format plot)
#' @note As a reminder, the returned ggplot object can be modified post-hoc
#' @references \href{http://www.cmap.polytechnique.fr/~lepennec/R/Radar/RadarAndParallelPlots.html}{Erwan Le Pennec - CMAP}
#' @export
ez.radarmap = function(df, id, stats="mean", line.width=1, xangle=0, text.size=0.8, facet=FALSE, facet.text.size=1, color=id, line.style=NULL){
    by = sym(id)
    # geom_polygon connects together, no fill
    # geom_line draw legend (the legend by polygon is hallow)
    .plot(substitute(df), df, {
        # 1) summarise
        !!(if (stats!='none') expr({
            df = dplyr::group_by(df, !!by) %>% dplyr::summarise(dplyr::across(dplyr::everything(), function(v) (!!sym(stats))(v, na.rm=TRUE)))
        }))
        # 2) rescale
        df = data.frame(lapply(df, ez.rescale01), check.names=FALSE)
        # 3) to long format
        df = tidyr::gather(df, variable, value, -!!by, factor_key=TRUE)
        # 4) plot
        ggplot(df, aes(x=variable, y=value, group=!!by, color=!!by, linetype=!!by)) +
            geom_polygon(fill=NA, linewidth=!!line.width, show.legend=FALSE) +
            !!(if (facet) expr(facet_wrap(~ !!by)) else expr(geom_line(linewidth=!!line.width))) +
            theme(axis.text.x=element_text(size=rel(!!text.size), angle=!!xangle), axis.ticks.y=element_blank(), axis.text.y=element_blank(),
                axis.ticks.x=!!(if (facet) quote(element_blank())), strip.text.x=!!(if (facet) expr(element_text(size=rel(!!facet.text.size))))) +
            labs(x='', y='') +
            guides(color=!!(if (facet) 'none' else quote(guide_legend(ncol=2)))) +
            coord_radar() +
            !!(if (is.null(color)) expr(scale_color_manual(values=rep('black', nlevels(factor(df[[!!id]])))))) +
            !!(if (is.null(line.style)) expr(scale_linetype_manual(values=rep('solid', nlevels(factor(df[[!!id]]))))))
    })
}

#' visualize where all the NAs of a dataframe are
#' @param df data frame in wide format
#' @param id a column name as id, will be shown as y axis, quoted "", eg, subject ID; if id not given, internally add row# as id
#' @param color color of missing values, eg, "red"
#' @param xangle the x axis label angle, default=270 (vertical), suggests 330 if label is not too long
#' @param basesize base font size
#' @param xsize x axis label font relative size
#' @param ysize y axis label font relative size
#' @return a ggplot object (+theme_apa() to get apa format plot)
#' @export
ez.wherena = function(df,id=NULL,color="red",xangle=270,basesize=9,xsize=1,ysize=1){
    .missmap(df)
    cat('See another plot view in a moment...\n')
    if (interactive()) Sys.sleep(3) # in seconds

    # https://stackoverflow.com/a/8317303/2292993
    # print at end as summary
    NAs = sapply(df, function(x) sum(is.na(x)))

    if (is.null(id)) {
        id = 'AutoRowID'
        df[[id]] = 1:nrow(df)
    }
    cols = setdiff(names(df), id)
    df[cols] = lapply(df[cols], function(v) as.numeric(is.na(v)))
    p = ez.heatmap(df, id, colors=c("blue", "white", color), legend.position="none", xangle=xangle, basesize=basesize, xsize=xsize, ysize=ysize)
    # leave out the row labels that would overlap
    p = p + guides(y=guide_axis(check.overlap=TRUE))

    cat('\nNumber of NAs in the data frame:')
    print(NAs)
    cat('=====================Done!=====================\n')
    return(p)
}

# draws where values are missing, the variables with the most missing on the left
# from missmap() of package amelia
.missmap = function(df) {
    n = nrow(df); p = ncol(df); col = c("wheat", "darkred")
    missing = is.na(df)[, rev(order(colMeans(is.na(df)))), drop=FALSE]
    # rows from top to bottom
    image(x=1:p, y=1:n, z=t(!missing[n:1,,drop=FALSE]), axes=FALSE,
          col=if (any(missing)) col else col[2], xlab="", ylab="", main='Missingness Map (most-->least)')
    axis(1, lwd=0, labels=colnames(missing), las=2, at=1:p, padj=.5, pos=4, cex.axis=.8)
    # a label for every 15th row
    rows = seq(1, n, by=15)
    axis(2, lwd=0, labels=rownames(df)[rows], las=2, at=n+1-rows, cex.axis=.8)
    par(xpd=TRUE)
    legend(x=p*1.07, y=n*1.07, col=col, bty="n", xjust=1, legend=c("Missing", "Observed"), fill=col, horiz=TRUE)
}

#' plot count data
#' @description plot count data, eg, ez.countplot(iris, 'Species'). See also \code{\link{ez.piechart}} \code{\link{ez.hist}}
#' @param cmd like "x", c("x1", "x2", "x3"), "x|z", "x|z a" where x z a are all discrete.
#' @param position so far can only be "stack", "fill", "both". ('dodge' not supported yet)
#' @param alpha bar alpha value
#' @param title.size font size of the title
#' @param n.size set to 0 to hide count/percentage
#' @param n.angle 0, 45, 90, 180, 270
#' @param n.type 1 = n for stack, pct for fill; 2 = pct for stack, n for fill; 3 = n (pct) for stack, pct (n) for fill; 4 = pct (n) for stack, n (pct) for fill
#' @param width  the width of bar/bin itself
#' @param facet  one of 'cols', 'rows', 'wrap'
#' @inheritParams ez.barplot
#' @return a ggplot object (+theme_apa() to get apa format plot), +scale_y_continuous(limits=c(-5,8),breaks=seq(-5,8,by=2),oob=scales::rescale_none), +theme(axis.text.y = element_blank(), axis.ticks.y = element_blank())
#' \cr see http://stackoverflow.com/a/31437048/2292993 for discussion
#' @export
ez.countplot = function(df,cmd,position='both',color='color',colors=ez.palette("Zhu"),alpha=1,title.size=20,n.size=5.5,n.angle=0,n.type=3,width=0.7,ylab=NULL,xlab=NULL,zlab=NULL,legend.position='top',legend.direction="horizontal",legend.box=TRUE,legend.size=c(0,10),facet='cols',theme.apa=TRUE) {
    if (position=='both') {
        args = .args(ez.countplot, environment())
        plots = lapply(c('stack','fill'), function(position) .again(ez.countplot, args, position=position))
        return(ggmultiplot(plotlist=plots,cols=1))
    }

    # "x1/x2/x3" or c("x1", "x2", "x3"), else "x|z" or "x|z a"
    vars = .plot.vars(paste0(cmd,collapse='/'), 1:99, '[~|/ ]+')
    fisher = NULL ; panels = NULL
    if (!any(grepl('[~|]',cmd))) {
        x = quote(theKey); z = quote(theValue)
        counts = expr({
            counts = tidyr::gather(df, 'theKey', 'theValue', dplyr::all_of(!!vars)) %>%
                # keep factor order
                ez.factorder('theKey', ord=!!(if (position=='fill') rev(vars) else vars)) %>%
                ez.factorder('theValue', ord=levels(df[[!!vars[1]]])) %>%
                ezR:::.count.pct(c('theKey','theValue'), 'theKey')
        })
        if (is.null(xlab)) xlab = ''
    } else {
        vars = .plot.vars(cmd,2:3)
        x = sym(vars[1]); z = sym(vars[2])
        # percentage within x, and within the panel
        counts = expr({counts = ezR:::.count.pct(df, !!vars, !!c(vars[-(1:2)],vars[1]))})
        if (length(vars)==2) {
            # only available for two factors
            fisher = tryCatch(.p.text(fisher.test(ez.2factor(df[[vars[1]]]),ez.2factor(df[[vars[2]]]))$p.value), error=function(e) 'N.A.')
            fisher = sprintf(', p = %s (Fisher)', fisher)
        } else {
            panels = .plot.facet(facet, sym(vars[3]))
        }
    }
    stack = position=='stack'
    if (is.null(ylab)) ylab = if (stack) 'Count' else 'Percentage'
    text = sym((if (stack) c('n.str','pct.str','n.pct.str','pct.n.str') else c('pct.str','n.str','pct.n.str','n.pct.str'))[n.type])
    if (!is.null(zlab) && legend.size[1]==0) legend.size[1] = 10    # change default legend title size 0

    .plot(substitute(df), df, {
        df = ez.dropna(df, !!vars)
        !!counts
        # http://ggplot2.tidyverse.org/articles/releases/ggplot2-2.2.0.html#stacking-bars
        ggplot(counts, aes(x=!!x, y=n, fill=!!z)) +
            geom_bar(position=!!(if (stack) quote(position_stack(reverse=TRUE)) else quote(position_fill(reverse=TRUE))), stat='identity', alpha=!!alpha, width=!!width) +
            geom_text(aes(label=!!text, y=!!(if (stack) quote(pct.pos) else quote(n.pos))), color='white', size=!!n.size, angle=!!n.angle) +
            !!.plot.fill(color, colors) +
            labs(x=!!xlab, y=!!ylab, fill=!!zlab) +
            ggtitle(paste0('N = ', nrow(df), !!fisher)) +
            !!(if (!stack) quote(scale_y_continuous(labels=scales::percent))) +
            !!(if (!stack) quote(coord_flip())) +
            !!panels +
            !!.plot.legend(legend.position, legend.box, legend.direction, legend.size) +
            !!(if (theme.apa) expr(theme_apa(title.size=!!title.size)) else expr(theme(plot.title=element_text(size=!!title.size, face='bold')))) +
            # hide axis (unnecessary for countplot)
            !!(if (stack) quote(theme(axis.text.x=element_blank(), axis.ticks.x=element_blank())) else quote(theme(axis.text.y=element_blank(), axis.ticks.y=element_blank())))
    })
}

#' pie chart
#' @param cmd a single col name
#' @param start   offset of starting point from 12 o'clock in radians eg, pi/3
#' @param direction   1, clockwise; -1, anticlockwise
#' @param alpha pie alpha value
#' @param n.size set to 0 to hide count/percentage
#' @param n.type 1 = pct; 2 = n; 3 = pct (n); 4 = n (pct)
#' @param n.angle 0, 45, 90, 180, 270
#' @param ylab  y label
#' @param xlab  x label
#' @inheritParams ez.barplot
#' @return a ggplot object (+theme_apa() to get apa format plot), +scale_y_continuous(limits=c(-5,8),breaks=seq(-5,8,by=2),oob=scales::rescale_none)
#' \cr see http://stackoverflow.com/a/31437048/2292993 for discussion
#' @export
ez.piechart = function(df,cmd,start=0,direction=1,color='color',colors=ez.palette("Zhu"),alpha=1,n.size=5.5,n.type=3,n.angle=0,ylab='',xlab='',zlab=NULL,legend.position='top',legend.direction="horizontal",legend.box=TRUE,legend.size=c(0,10),xangle=0,vjust=NULL,hjust=NULL,theme.apa=TRUE) {
    x = .plot.vars(cmd,1)
    text = sym(c('pct.str','n.str','pct.n.str','n.pct.str')[n.type])
    if (!is.null(zlab) && legend.size[1]==0) legend.size[1] = 10    # change default legend title size 0

    .plot(substitute(df), df, {
        df = ez.dropna(df, !!x)
        counts = ezR:::.count.pct(df, !!x)
        ggplot(counts, aes(x='', y=n, fill=!!sym(x))) +
            geom_bar(position=position_fill(reverse=TRUE), stat='identity', alpha=!!alpha, width=1) +
            geom_text(aes(label=!!text, y=n.pos), color='white', size=!!n.size, angle=!!n.angle) +
            !!.plot.fill(color, colors) +
            # note that xylab internally twised because of coord_polar()
            labs(x=!!xlab, y=!!(if (ylab=='') x else ylab), fill=!!zlab) +
            ggtitle(paste0('N = ', nrow(df))) +
            coord_polar(theta='y', start=!!start, direction=!!direction) +
            !!.plot.legend(legend.position, legend.box, legend.direction, legend.size) +
            !!(if (theme.apa) expr(theme_apa())) +
            # https://github.com/tidyverse/ggplot2/issues/2058
            # https://github.com/tidyverse/ggplot2/issues/2242
            # axis.text seems to have a bug. so always use:
            # axis.line.x, axis.line.y
            # axis.ticks.x, axis.ticks.y
            # axis.text.x, axis.text.y
            # axis.title.x, axis.title.y
            theme(axis.ticks.x=element_blank(), axis.ticks.y=element_blank(),
                axis.line.x=element_blank(), axis.line.y=element_blank(),
                axis.text.x=element_blank(), axis.text.y=element_blank(),
                panel.background=element_rect(fill='white', color='white'))
    })
}

#' plot continous data
#' @param x df or vector, if vector cmd ignored
#' @param cmd like "x, x|z, x|z a" where x z a are all discrete
#' @param bins  number of bins (alternatively pass bidwidth that depends on the scale of variable)
#' @param density when true ignore bins, plot density (sort of smoothed histogram); when false plot normal histogram
#' @param xline draw red line(s) on x axis, eg, 2.5 or c(2.5,4). NULL=mean(df[[xx]])
#' @param alpha bar alpha value
#' @param facet  one of 'cols', 'rows', 'wrap'
#' @param ... passed to \code{\link[ggplot2]{geom_histogram}} or \code{\link[ggplot2]{geom_density}}
#' @inheritParams ez.barplot
#' @return a ggplot object (+theme_apa() to get apa format plot), +scale_y_continuous(limits=c(-5,8),breaks=seq(-5,8,by=2),oob=scales::rescale_none)
#' \cr see http://stackoverflow.com/a/31437048/2292993 for discussion
#' @export
ez.hist = function(x,cmd,bins=60,density=FALSE,xline=NULL,color='color',colors=ez.palette("Zhu"),alpha=0.5,ylab=NULL,xlab=NULL,zlab=NULL,legend.position='top',legend.direction="horizontal",legend.box=TRUE,legend.size=c(0,10),xangle=0,vjust=NULL,hjust=NULL,facet='cols',theme.apa=TRUE,...) {
    data = substitute(x)
    if (is.data.frame(x)) {
        df = x
    } else {
        # a vector, named as the caller wrote it
        cmd = make.names(deparse1(data))
        df = stats::setNames(data.frame(x), cmd)
        data = rlang::call2('data.frame', !!!stats::setNames(list(data),cmd))
    }

    # x, x|z, x|z a
    vars = .plot.vars(cmd,1:3)
    xx = vars[1]
    z = if (length(vars)>1) sym(vars[2])
    if (is.null(z)) {
        if (is.null(xline)) xline = mean(df[[xx]],na.rm=TRUE)
        legend.position = 'none'; zlab = NULL
    } else {
        xline = NULL
    }
    if (!is.null(zlab) && legend.size[1]==0) legend.size[1] = 10    # change default legend title size 0

    .plot(data, df, {
        df = ez.dropna(df, !!vars)
        ggplot(df, aes(x=!!sym(xx), fill=!!z)) +
            !!(if (density) expr(geom_density(alpha=!!alpha, !!!list(...))) else expr(geom_histogram(alpha=!!alpha, bins=!!bins, !!!list(...)))) +
            !!(if (!is.null(z)) .plot.fill(color, colors)) +
            labs(x=!!xlab, y=!!ylab, fill=!!zlab) +
            ggtitle(!!(if (is.null(z)) expr(sprintf('N = %d, M = %.2f', nrow(df), mean(df[[!!xx]]))) else quote(paste0('N = ', nrow(df))))) +
            !!(if (!is.null(xline)) expr(geom_vline(xintercept=!!xline, color='red'))) +
            !!(if (!is.null(xline)) expr(annotate('text', x=!!xline, y=0, label=!!sprintf('%.2f',xline)))) +
            !!(if (length(vars)==3) .plot.facet(facet, sym(vars[3]))) +
            !!.plot.legend(legend.position, legend.box, legend.direction, legend.size) +
            theme(axis.text.x=element_text(angle=!!xangle, vjust=!!vjust, hjust=!!hjust)) +
            !!(if (theme.apa) expr(theme_apa()))
    })
}
