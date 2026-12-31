# bar, line, xy, heat map, correlation map, radar, missing values, count, pie, histogram

#' show the ggplot2 or lattice code of a plot of Rez, to copy and adapt it, and draw the plot
#' @param pp a plot made by Rez
#' @return the code as text, invisibly. The same as pp$gghistory
#' @examples
#' \dontrun{
#' pp = ez.barplot(iris, "Sepal.Length~Species")
#' gghistory(pp)
#' }
#' @export
gghistory = function(pp){
  cat(pp$gghistory)
  print(pp)
  return(invisible(pp$gghistory))
}

#' draw a plot in the middle of a pipe, and pass its data on to the next plot
#' @param pp a ggplot object
#' @return the data of the plot: pp$df, or pp$data if there is no pp$df
#' @examples
#' library(ggplot2)
#' p1 = ggplot(iris, aes(Sepal.Length, Petal.Length)) + geom_point()
#' ggpass(p1) |> ggplot(aes(Species)) + geom_bar()
#' @export
ggpass = function(pp){
    if ('ggplot' %in% class(pp)) {
        df=if (is.null(pp[['df']])) pp[['data']] else pp[['df']]
        print(pp)
        return(df)
    }
}

#' bar plot of group means with standard errors and posthoc tests
#' @details With "y~x" and covariates, it also prints an anova or ancova (\code{\link{ez.anovas1b}}) and draws brackets with its posthoc tests.
#' With covariates, the bars are adjusted means.
#' @param df data frame in long format. If a person has several rows, the standard error may be wrong, because all rows count as independent
#' \cr         if it is already summary data, use mutate(tidyr::uncount(counter), value = 1) to turn into long format
#' @param cmd "y~x", "y~x|z", "y~x|z,a", where y (axis) is continuous, x (axis) and z, a (legend, combined) are discrete, or "y~x+a+b" with covariates a and b. See \link{ez.cmd}
#' @param color  "color" uses colors, "bw" shades of grey
#' @param colors colors of the groups, see \code{\link{ez.palette}}. Ignored if color="bw"
#' @param bar.gap  distance between the bars of one x, from center to center
#' @param bar.width  the width of bar itself
#' @param error.size  the thickness of error bar (vertical and horizontal lines)
#' @param error.gap  distance between the error bars of one x, should be equal to bar.gap
#' @param error.width the width of error bar (horizontal lines), 0 shows only vertical lines
#' @param error.direction  "both", "max" (up only), "min" (down only)
#' @param ylimits  both ends of the y axis, e.g., c(0,0.5). NULL=automatic
#' @param ybreaks  numbers on the y axis, e.g., seq(0,0.5,by=0.1). Only used if ylimits is set
#' @param ylab  title of the y axis. NULL=name of the variable
#' @param xlab  title of the x axis. NULL=name of the variable
#' @param zlab  title of the legend, only if there is a z. NULL=none, unless legend.size shows it
#' @param legend.position  legend position 'top', 'bottom', 'left', 'right', 'none', or a position in the plot c(x,y):
#' \cr         c(0,0) is the "bottom left" and c(1,1) the "top right"
#' \cr         without z, there is no legend
#' @param legend.direction  "horizontal" or "vertical"
#' @param legend.box  whether to draw a box around the legend
#' @param legend.size c(title,text): font size of the title of the legend (0=hide), and of its text and symbols
#' @param xangle  angle of the text of the x axis
#' @param vjust  vertical adjustment of this text, 0-1. NULL=default
#' @param hjust  horizontal adjustment of this text, 0-1. NULL=default
#' @param print2scr print the anova (in APA format), only for "y~x" with or without covariates
#' @param point add the data points (not adjusted for covariates)
#' @param point.jitter how much the points are spread horizontally
#' @param point.size size of the points
#' @param point.alpha transparency of the points, 0-1
#' @param point.color color of the points
#' @param theme.apa apply \code{\link{theme_apa}}
#' @param reorder whether to sort x by the means shown
#' @param reorder.direction 'az' from the smallest to the largest mean, 'za' the reverse
#' @param signif  add brackets with the posthoc tests, only for "y~x" with or without covariates
#' @param p.style how p is written at the brackets: "star" (****,***,**,*,ns), "value" (.003), "sign" (= .003), "p" (p = .003), "raw" (not rounded), see \code{\link{ez.p}}
#' @param pe how p < .001 is written: TRUE like 3.14e-04, FALSE as < .001 or < .0001
#' @param showns TRUE shows all brackets, FALSE only those with p <= .05
#' @param comparisons which pairs of groups get a bracket: a list of vectors with two names or two numbers of groups.
#'   NULL=all pairs. With this, also give annotations, a text for each pair.
#'   e.g., comparisons = list(c("compact", "pickup"), c("subcompact", "suv"))
#' @param annotations text at each bracket. NULL=p values or stars of the posthoc tests, eg,
#'   annotations = c("First", "Second"), formatC(0.92, digits=1)
#' @param map_signif_level has no effect, because the text is already in annotations. Use p.style="star" for stars
#' @param y_position y positions of the brackets. NULL=automatic
#' @param xmin,xmax positions of the left and right ends of the brackets. NULL=automatic
#' @param margin_top distance between the highest value and the first bracket, as a fraction of the total height
#' @param step_increase distance between one bracket and the next, as a fraction of the total height
#' @param extend_line makes the horizontal line of a bracket longer, or shorter if negative
#' @param tip_length length of the ends of a bracket that point down to the bars, as a fraction of the total height
#' @param size width of the lines of the brackets
#' @param textsize size of the text at the brackets
#' @param family font of this text
#' @param vjust2 moves this text down (positive) or up (negative)
#' @param parse whether this text is math notation, see \code{\link{plotmath}}
#' @param manual passed to \code{\link[ggsignif]{geom_signif}}, for different annotations in each panel
#' @param orientation direction of the brackets, "x" or "y". NA=automatic
#' @param na.rm TRUE leaves out brackets without a text silently, FALSE with a warning
#' @param ...  passed to \code{\link[ggsignif]{geom_signif}}
#' @return a ggplot object, which can be changed with +, eg, +scale_y_continuous(limits=c(-5,8),breaks=seq(-5,8,by=2),oob=scales::rescale_none)
#' \cr see http://stackoverflow.com/a/31437048/2292993 for discussion
#' @examples
#' ez.barplot(iris, "Sepal.Length~Species")
#' ez.barplot(iris, "Sepal.Length~Species+Petal.Width", p.style="p")    # adjusted means, p as text
#' ez.barplot(mtcars, "mpg~cyl|am", zlab="Transmission", ylimits=c(0,35))
#' @seealso \code{\link{ez.lineplot}}, \code{\link{ez.violinplot}}, \code{\link{ez.anovas1b}}, \code{\link{ez.palette}}, \code{\link{ez.gallery}}
#' @export
ez.barplot = function(df,cmd,color='color',colors=ez.palette("Default"),bar.gap=0.7,bar.width=0.7,error.size=0.7,error.gap=0.7,error.width=0.3,error.direction='both',ylimits=NULL,ybreaks=NULL,ylab=NULL,xlab=NULL,zlab=NULL,legend.position='top',legend.direction="horizontal",legend.box=TRUE,legend.size=c(0,10),xangle=0,vjust=NULL,hjust=NULL,print2scr=TRUE,
    point=FALSE,point.jitter=0.15,point.size=1.5,point.alpha=1,point.color='grey55',theme.apa=TRUE,
    reorder=FALSE,reorder.direction='az',
    signif=TRUE,p.style='star',pe=TRUE,showns=FALSE,comparisons=NULL,annotations=NULL,map_signif_level=FALSE,y_position=NULL,xmin=NULL,xmax=NULL,margin_top=0.1,step_increase=0.5,extend_line=0,tip_length=0.15,size=0.5,textsize=3.88,family="",vjust2=0.4,parse=FALSE,manual=FALSE,orientation=NA,na.rm=TRUE,...) {
    data = substitute(df)    # before df is changed
    v = .cmd(cmd, c("y~x","y~x|z","y~x|z,a","y~x+a+b"), df)
    several = !is.null(v$z)
    signif = signif & !several

    ordered = NULL
    if (reorder) {
        res = ez.anovas1b(df,v$y,v$x,v$covar,report=FALSE,view=FALSE,plot=FALSE,error=TRUE)
        # "L1\t2.68\tL2\t2.88\tL3\t1.66"
        means = strsplit(res$means,'\\t')[[1]]
        # https://stackoverflow.com/a/13462110/2292993
        clvl = means[c(TRUE,FALSE)]; cmean = ez.num(means[c(FALSE,TRUE)])
        clvl = clvl[order(cmean, decreasing=reorder.direction!='az')]
        df = ez.factorder(df,v$x,ord=clvl)
        ordered = expr({df = ez.factorder(df, !!v$x, ord=!!clvl)})
    }

    brackets = NULL
    if (signif) {
        res = ez.anovas1b(df,v$y,v$x,v$covar,report=FALSE,view=FALSE,plot=FALSE,error=TRUE,p.style=p.style,pe=pe)
        ## "(L2 - L1) p = .95; (L3 - L1) p < .001; (L3 - L2) p = 1.00; "
        # if (is.null(annotations)) {annotations = stringr::str_extract_all(res$posthoc_tukey,'p [=\\<] \\d*\\.\\d+')[[1]]}
        # (Join website/promote organization - Promiting an even) 8.90e-04; (Selling a product - Donation appeal) .78;
        lvls = stringr::str_match_all(res$posthoc_tukey,'\\((.+?) - (.+?)\\) ')[[1]][,2:3,drop=FALSE]
        pairs = lapply(seq_len(nrow(lvls)), function(r) lvls[r,])
        if (is.null(comparisons)) comparisons = pairs
        if (is.null(annotations)) {
            # with any p.style: .011, < .001, = .011, p = .011, 3.22e-04, ***, ns
            ptext = '\\) ((?:p )?(?:[=<] )?[\\w.*+-]+);'
            annotations = stringr::str_match_all(res$posthoc_tukey,ptext)[[1]][,2]
            if (!showns) {
                # re-calculate p values to remove non-siginificant ones
                res = ez.anovas1b(df,v$y,v$x,v$covar,report=FALSE,view=FALSE,plot=FALSE,error=TRUE,p.style='raw',pe=TRUE)
                # should have only p values in numbers or scientific notations (+ for 0.00e+00)
                annotations2 = stringr::str_match_all(res$posthoc_tukey,ptext)[[1]][,2]
                annotations2 = ez.num(annotations2,force=TRUE)
                annotations[!((annotations2<=.05) %in% TRUE)]=NA
            }
            # the text of the pairs that were asked for, as names or numbers of the groups
            groups = strsplit(res$lvls,'\t',fixed=TRUE)[[1]]
            same = function(asked) which(vapply(pairs, setequal, NA, if (is.numeric(asked)) groups[asked] else asked))
            found = lapply(comparisons, same)
            if (any(lengths(found)!=1)) stop('comparisons must be pairs of these groups: ', toString(groups), call.=FALSE)
            annotations = annotations[unlist(found)]
        }
        # ggsignif::geom_signif: when comparisons are passed, test is ignored
        brackets = expr(ggsignif::geom_signif(comparisons=!!comparisons, annotations=!!annotations, map_signif_level=!!map_signif_level, y_position=!!y_position, xmin=!!xmin, xmax=!!xmax, margin_top=!!margin_top, step_increase=!!step_increase, extend_line=!!extend_line, tip_length=!!tip_length, size=!!size, textsize=!!textsize, family=!!family, vjust=!!vjust2, parse=!!parse, manual=!!manual, orientation=!!orientation, na.rm=!!na.rm, !!!list(...)))
    }

    if (print2scr & !several) {ez.anovas1b(df,v$y,v$x,v$covar,report=TRUE,view=FALSE,plot=FALSE,error=TRUE)}

    ancova = !is.null(v$covar)
    vars = v$vars; y = sym(v$y); x = sym(v$x)
    if (ancova) {
        if (point) ez.pprint('Attention: Point values are not adjusted! Mean (SE) are.','red')
        predictors = Reduce(function(a,b) expr(!!a + !!b), syms(vars[-1]))
        means = expr({
            df = ez.2factor(df, !!v$x)
            means = aov(!!y ~ !!predictors, data=df) %>% effects::effect(!!v$x, .) %>% data.frame() %>%
                ez.colrn(c('fit'='avgAverage'), col='fit') %>% ez.factorder(!!v$x, ord='as')
        })
    } else {
        means = .plot.means(y, vars[-1])
    }
    single = !several
    fill = if (single) x else if (is.null(v$a)) sym(v$z) else quote(zzaa)
    combined = if (!is.null(v$a)) expr({
        means = tidyr::unite(means, zzaa, !!c(v$z,v$a)) %>% ez.2factor('zzaa')
    })
    errors = .plot.errors(error.direction)

    .plot(data, df, {
        !!ordered
        df = ez.dropna(df, !!vars)
        !!(if (!ancova) .plot.factors(df, vars[-1]))
        !!means
        !!combined
        # The width in geom_bar controls the bar width in relation to the x-axis
        # while the width in position_dodge control the width of the space given to both bars also in relation to the x-axis.
        # color = outline color of bar
        ggplot(means, aes(x=!!x, y=avgAverage, fill=!!fill)) +
            geom_bar(position=position_dodge(width=!!bar.gap), stat='identity', width=!!bar.width, color='black') +
            !!.plot.fill(color, colors) +
            geom_errorbar(aes(ymin=!!errors$min, ymax=!!errors$max), linewidth=!!error.size, width=!!error.width, position=position_dodge(width=!!error.gap)) +
            labs(x=!!xlab, y=!!(if (is.null(ylab)) v$y else ylab), fill=!!(if (!single) zlab)) +
            !!(if (point && single) expr(geom_point(aes(x=!!x, y=!!y), data=df, position=position_jitter(width=!!point.jitter, height=0), size=!!point.size, alpha=!!point.alpha, color=!!point.color))) +
            !!.plot.legend(if (single) 'none' else legend.position, legend.box, legend.direction, legend.size, zlab) +
            theme(axis.text.x=element_text(angle=!!xangle, vjust=!!vjust, hjust=!!hjust)) +
            !!(if (!is.null(ylimits)) expr(scale_y_continuous(limits=!!ylimits, breaks=!!ybreaks, oob=scales::rescale_none))) +
            !!brackets +
            !!(if (theme.apa) expr(theme_apa()))
    })
}

#' line plot of group means with standard errors
#' @param cmd "y~x", "y~x|z", "y~x|z,a", where y (axis) is continuous, x (axis) and z, a (legend, combined) are discrete. See \link{ez.cmd}
#' @param line.width  width of the lines
#' @param error.size  the thickness of error bar line
#' @param error.gap  distance between the error bars at one x. Leave it at 0, because the lines do not move with them
#' @param error.width the width of the bar of error
#' @param error.direction  'both', 'max' (up only), 'min' (down only)
#' @inheritParams ez.barplot
#' @return a ggplot object, which can be changed with +, eg, +scale_y_continuous(limits=c(-5,8),breaks=seq(-5,8,by=2),oob=scales::rescale_none)
#' \cr see http://stackoverflow.com/a/31437048/2292993 for discussion
#' @examples
#' ez.lineplot(mtcars, "mpg~cyl")
#' ez.lineplot(mtcars, "mpg~cyl|am", zlab="Transmission")
#' @seealso \code{\link{ez.barplot}}, \code{\link{ez.xyplot}}
#' @export
ez.lineplot = function(df,cmd,colors=ez.palette("Default"),line.width=0.7,error.size=0.7,error.gap=0,error.width=0.3,error.direction='both',ylab=NULL,xlab=NULL,zlab=NULL,legend.position='top',legend.direction="horizontal",legend.box=TRUE,legend.size=c(0,10),xangle=0,vjust=NULL,hjust=NULL,theme.apa=TRUE) {
    v = .cmd(cmd, c("y~x","y~x|z","y~x|z,a"), df)
    vars = v$vars; y = sym(v$y); x = sym(v$x)
    z = if (!is.null(v$z)) sym(v$z)
    combined = if (!is.null(v$a)) expr({
        means = tidyr::unite(means, !!z, !!c(v$z,v$a)) %>% ez.2factor(!!v$z) %>% ez.factorder(!!v$z)
    })
    if (is.null(z)) {zlab = NULL; legend.position = 'none'}
    errors = .plot.errors(error.direction)

    .plot(substitute(df), df, {
        df = ez.dropna(df, !!vars)
        !!.plot.factors(df, c(v$z,v$a))
        !!.plot.means(y, vars[-1])
        !!combined
        ggplot(means, aes(x=!!x, y=avgAverage, group=!!(if (is.null(z)) 1 else z))) +
            geom_point(aes(shape=!!z, color=!!z)) +
            geom_line(aes(linetype=!!z, color=!!z), linewidth=!!line.width) +
            geom_errorbar(aes(ymin=!!errors$min, ymax=!!errors$max, linetype=!!z, color=!!z), linewidth=!!error.size, width=!!error.width, position=position_dodge(width=!!error.gap)) +
            !!(if (!is.null(z)) expr(scale_color_manual(values=!!colors))) +
            !!(if (!is.null(combined) || (!is.null(z) && length(unique(df[[v$z]]))>6)) expr(scale_shape_manual(values=!!c(16,17,15,3,7,8,0:2,4:6,9:14)))) +
            labs(x=!!xlab, y=!!(if (is.null(ylab)) v$y else ylab), color=!!zlab, shape=!!zlab, linetype=!!zlab) +
            !!.plot.legend(legend.position, legend.box, legend.direction, legend.size, zlab) +
            theme(axis.text.x=element_text(angle=!!xangle, vjust=!!vjust, hjust=!!hjust)) +
            !!(if (theme.apa) expr(theme_apa()))
    })
}

#' line for each person across conditions, eg, before and after
#' @details The points are moved a little to the side, so that they do not cover each other.
#' @param df data frame in long format
#' @param cmd "y~x/g", "y~x|z/g", "y~x|z,a/g", where y is continuous or discrete (e.g., dx), x (axis), z and a (panels) are discrete, and g is the person, or whatever a line connects. See \link{ez.cmd}
#' \cr eg, "FinalMem~Attention/SubjectID", "FinalMem~Attention|Condition/SubjectID"
#' @param xangle  angle of the text of the x axis
#' @param vjust  vertical adjustment of this text, 0-1. NULL=default
#' @param hjust  horizontal adjustment of this text: 0=left, 1=right. NULL=default
#' @param facet  arrangement of the panels, one of 'cols', 'rows', 'wrap'
#' @inheritParams ez.barplot
#' @return a ggplot object, which can be changed with +, eg, +scale_y_continuous(limits=c(-5,8),breaks=seq(-5,8,by=2),oob=scales::rescale_none)
#' \cr see http://stackoverflow.com/a/31437048/2292993 for discussion
#' @examples
#' ez.xyplot(sleep, "extra~group/ID")
#' @seealso \code{\link{ez.lineplot}}
#' @export
ez.xyplot = function(df,cmd,ylab=NULL,xlab=NULL,xangle=0,vjust=NULL,hjust=NULL,facet='cols',theme.apa=TRUE){
    v = .cmd(cmd, c("y~x/g","y~x|z/g","y~x|z,a/g"), df)
    vars = v$vars; y = sym(v$y); x = sym(v$x); g = sym(v$g)
    panels = if (!is.null(v$a)) expr(facet_grid(!!sym(v$a) ~ !!sym(v$z))) else if (!is.null(v$z)) .plot.facet(facet, sym(v$z))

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

#' plot a table of numbers as colors, eg, a correlation matrix
#' @param df data frame in wide format: a column with the names of the rows, and columns of numbers
#' @param id name of the column with the names of the rows, shown on the y axis
#' @param show.values whether to write the numbers into the plot
#' @param remove.zero write numbers as correlations: with two digits and without the 0 before the point, .02 (0.00 becomes "<.01").
#' Only for show.values=TRUE
#' @param xangle angle of the x axis labels, 270=vertical. 330 is good if the names are not too long
#' @param colors colors for low, zero and high values
#' @param basesize base font size
#' @param xsize relative size of the x axis labels
#' @param ysize relative size of the y axis labels
#' @param legend.position "bottom", "top", "left", "right", "none"
#' @inheritParams ez.barplot
#' @return a ggplot object
#' @examples
#' r = data.frame(ez.r(mtcars[1:5]))
#' r$id = rownames(r)
#' ez.heatmap(r, "id", show.values=TRUE)
#' @seealso \code{\link{ez.corrmap}}
#' @export
ez.heatmap = function(df, id, show.values=FALSE, remove.zero=TRUE, xangle=270, colors=c("blue", "white", "red"), basesize=9, xsize=1, ysize=1, legend.position="right",theme.apa=TRUE){
    # theme_apa() sets its own size
    size = function(share) if (theme.apa) 16*share else expr(rel(!!share))
    .plot(substitute(df), df, {
        df = tidyr::gather(df, key, value, -!!sym(id), factor_key=TRUE)
        df[[!!id]] = factor(df[[!!id]], rev(unique(as.character(df[[!!id]]))))
        ggplot(df, aes(x=key, y=!!sym(id))) +
            geom_tile(aes(fill=value)) +
            scale_fill_gradient2(low=!!colors[1], mid=!!colors[2], high=!!colors[3]) +
            !!(if (show.values) expr(geom_text(aes(label=!!(if (remove.zero) expr(Rez::.heatmap.text(value)) else quote(value)))))) +
            scale_x_discrete('', expand=c(0,0)) +
            scale_y_discrete('', expand=c(0,0)) +
            theme_grey(base_size=!!basesize) +
            !!(if (theme.apa) expr(theme_apa())) +
            theme(legend.position=!!legend.position, axis.ticks=element_blank(),
                axis.text.x=element_text(angle=!!xangle, size=!!size(xsize), hjust=0), axis.text.y=element_text(size=!!size(ysize)))
    })
}

#' correlations with two digits, without leading 0: 0.05 -> .05, -0.05 -> -.05, 0.001 -> <.01, for the recorded code of plots
#' @param value numbers
#' @keywords internal
#' @export
.heatmap.text = function(value) {
    text = sub('^(-?)0+', '\\1', as.character(round(value,2)))
    text[text==''] = '<.01'
    text[value==0] = '0'
    ifelse(is.na(value), '', text)
}

#' plot the correlations of all columns, or between two sets of columns, wrapper of \code{\link[corrplot]{corrplot}}
#' @details Missing values are left out for each pair of columns (pairwise deletion). p values are not corrected for the number of correlations.
#' @param df data frame in wide format, should be all numeric
#' @param x,y two sets of columns, evaluated by \code{\link{ez.colsel}}: each x is correlated with each y. NULL for both=all columns with each other
#' @param cor.method "pearson" or "spearman"
#' @param sig.level correlations with a larger p are treated as insig says. 1=show all
#' @param insig what to do with these: "blank" (default) leaves them out, "pch" shows a cross, "p-value" shows p, "n" shows them as all others
#' @param type which part of the matrix, "lower" (default, below the diagonal), "upper" or "full". With x or y it is always "full"
#' @param method what to draw, "ellipse" (default), "circle", "square", "number", "pie", "shade" or "color". The area of circles and squares is the size of the correlation
#' @param tl.col color of the names of the variables
#' @param tl.cex size of the names. With tl.pos='n' a larger size gives a larger margin
#' @param tl.pos where the names are: "lt" left and top (default for type "full"), "ld" left and diagonal (for "lower"), "td" top and diagonal (for "upper"), "d" diagonal, "n" none. NULL=the default for type
#' @param tl.srt angle of the names in degrees
#' @param addgrid.col color of the grid. NA=no grid. NULL=no grid for the methods color and shade, otherwise grey
#' @param addCoef.col color of the correlations as numbers, eg, 'black'. NULL=no numbers
#' @param diag whether to show the diagonal. With x or y nothing is left out
#' @param order order of the variables, "original" (default), "AOE" (angle of the eigenvectors), "FPC" (first principal component), "hclust" (hierarchical clustering), "alphabet"
#' @param col colors from -1 to 1. NULL=blue to red
#' @param ... passed to \code{\link[corrplot]{corrplot}}
#' @return a list, invisibly: r, the correlations, with NA where p > sig.level, and p, all p values
#' @examples
#' result = ez.corrmap(mtcars)
#' result = ez.corrmap(mtcars, c("mpg","qsec"), c("wt","hp","disp"))
#' @seealso \code{\link{ez.corrmatrix}} for a table, \code{\link{ez.scatterplots}}, \code{\link{ez.heatmap}}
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
        x = ez.colsel(df,x); y = ez.colsel(df,y)
        # two sets of columns have no half or diagonal that could be left out
        type = 'full'; diag = TRUE
        a = .cor.matrix(df[,x,drop=FALSE]); b = .cor.matrix(df[,y,drop=FALSE])
        M = cor(a, b, use="pairwise", method=cor.method)
        # the t test of r, n = number of complete pairs
        n = crossprod(!is.na(a), !is.na(b))
        p.mat = 2*pt(-abs(M*sqrt(n-2)/sqrt(1-M^2)), n-2)
    }


    # increase tl.cex a bit to gain some margins for the map when tl.pos='n'
    if (!is.null(tl.pos)) {if (tl.pos=='n' & tl.cex < 1) {tl.cex = 1.5}}
    # add grid is like a mask/cover over the map (??)
    # a variable with itself has no p
    corrplot::corrplot(M, method = method, p.mat = ifelse(is.na(p.mat) & !is.na(M), 0, p.mat), sig.level = sig.level,  insig = insig,
                       tl.col = tl.col, tl.cex = tl.cex, tl.pos = tl.pos,
                       order = order,
                       col = col, addgrid.col = addgrid.col, type=type, tl.srt=tl.srt, addCoef.col=addCoef.col, diag=diag, ...)

    # both in the order of the columns, whatever the order in the plot
    M[which(p.mat > sig.level)] = NA
    return(invisible(list(r=M,p=p.mat)))
}

#' rescale numbers so that the largest is 1, and negative numbers are avoided
#' @details First the minimum is subtracted, but only if it is negative. Then all is divided by the maximum. So positive numbers keep their ratio,
#' and the smallest one does not become 0.
#' @param x a vector
#' @return the new vector. If x is not numeric, x itself
#' @examples
#' ez.rescale01(c(5,10))     # 0.5 1
#' ez.rescale01(c(-5,10))    # 0 1
#' @seealso \code{\link{ez.scale}} for z scores
#' @export
ez.rescale01 = function (x) {
    if (is.numeric(x)) {
        # rng <- range(x, na.rm = TRUE)
        # result = (x - rng[1])/(rng[2] - rng[1])

        # get rid of negative values
        if (min(x, na.rm=TRUE)<0) {x = x - min(x, na.rm=TRUE)}
        # scale all postive to max of 1
        if (max(x, na.rm=TRUE)!=0) {x = x/max(x, na.rm=TRUE)}
        # not codes any more
        result = .put.labels(x, NULL, ez.labelvar(x))
    } else {
        result = x
    }
    return(result)
}

#' coordinate system of a radar plot, for ggplot2, with straight lines between the points
#' @param theta variable mapped to the angle, "x" or "y"
#' @param start where the first variable starts, in radians from 12 o'clock
#' @param direction 1, clockwise; -1, anticlockwise
#' @seealso \code{\link{ez.radarplot}}, \code{\link[ggplot2]{coord_polar}}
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

#' radar plot: the mean of many variables for each group, around a circle
#' @details Each variable is divided by its largest value first (\code{\link{ez.rescale01}}), so that all fit on one scale.
#' @param df a data frame with one column for the groups, all others numeric
#' @param id name of the column with the groups
#' @param stats what to show for each group, NA is left out: "mean", "median", "sd", "var". "none" if df already has only one row for each group
#' @param line.width width of the lines
#' @param xangle angle of the names of the variables
#' @param text.size relative size of the names of the variables, 0 to hide
#' @param facet TRUE makes a separate plot for each group, FALSE puts all in one plot
#' @param facet.text.size relative size of the names of the groups above the plots (only for facet=TRUE)
#' @param color NULL makes all lines black, otherwise each group has its color
#' @param line.style NULL makes all lines solid, any other value gives each group its line type
#' @return a ggplot object
#' @examples
#' ez.radarplot(iris, "Species")
#' @references Erwan Le Pennec, CMAP, Radar and parallel plots
#' @export
ez.radarplot = function(df, id, stats="mean", line.width=1, xangle=0, text.size=0.8, facet=FALSE, facet.text.size=1, color=id, line.style=NULL){
    by = sym(id)
    # geom_polygon connects together, no fill
    # geom_line draw legend (the legend by polygon is hallow)
    .plot(substitute(df), df, {
        !!.plot.factors(df, id)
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

#' show where a data frame has missing values, in two plots
#' @details The first plot has the variables with the most missing values on the left. The second one has all rows and columns in their order. Also prints
#' the number of missing values of each column.
#' @param df data frame in wide format
#' @param id name of a column for the labels of the y axis, eg, subject ID. NULL=number of the row
#' @param color color of missing values, eg, "red"
#' @param xangle angle of the x axis labels, 270=vertical. 330 is good if the names are not too long
#' @param basesize base font size
#' @param xsize relative size of the x axis labels
#' @param ysize relative size of the y axis labels
#' @return the second plot, a ggplot object
#' @examples
#' \dontrun{
#' ez.wherena(airquality)
#' }
#' @seealso \code{\link{ez.maxnp}} to choose variables with few missing values, \code{\link{ez.dropna}}, \code{\link{ez.colrm}}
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

#' bar plot of counts and percentages of categorical variables
#' @details For "x|z", the title has the p value of Fisher's exact test.
#' @param df a data frame with a row for each case, eg, person
#' \cr         if it is already summary data, use mutate(tidyr::uncount(counter), value = 1) to turn into long format
#' @param cmd "x", c("x1", "x2", "x3"), "x|z", "x|z,a", where x, z, a are all discrete. See \link{ez.cmd}
#' \cr "x": one bar, divided by the values of x
#' \cr "x|z": a bar for each x, divided by z, and "x|z,a" with a panel for each a
#' \cr c("x1", "x2", "x3"): a bar for each of several variables with the same values, eg, answers of a questionnaire
#' @param position "stack" for counts, "fill" for percentages (each bar is 100\%), "both" (default) for both plots, one above the other
#' @param alpha transparency of the bars, 0-1
#' @param title.size font size of the title
#' @param n.size font size of the counts and percentages, 0 to hide
#' @param n.angle angle of this text
#' @param n.type what this text shows: "n" as (5), "pct" as 20\%, "n.pct" as 5 (20\%), "pct.n" as 20\% (5). NULL="n.pct" for stack and "pct.n" for fill
#' @param width  width of the bars
#' @param facet  arrangement of the panels, one of 'cols', 'rows', 'wrap'
#' @param ylab title of the axis of the counts. NULL=Count or Percentage
#' @param xlab title of the axis of x. NULL=name of the variable
#' @param zlab title of the legend. NULL=none, unless legend.size shows it
#' @param legend.position legend position 'top', 'bottom', 'left', 'right', 'none', or a position in the plot c(x,y):
#' \cr         c(0,0) is the "bottom left" and c(1,1) the "top right"
#' @inheritParams ez.barplot
#' @return a ggplot object (for position="both" nothing, the plots are only drawn), which can be changed with +, eg, +scale_y_continuous(limits=c(-5,8),breaks=seq(-5,8,by=2),oob=scales::rescale_none)
#' \cr see http://stackoverflow.com/a/31437048/2292993 for discussion
#' @examples
#' ez.countplot(MASS::survey, 'Exer|Sex')
#' ez.countplot(MASS::survey, 'Smoke', position='stack')
#' @seealso \code{\link{ez.piechart}}, \code{\link{ez.hist}}, \code{\link{ez.fishers}}
#' @export
ez.countplot = function(df,cmd,position='both',color='color',colors=ez.palette("Default"),alpha=1,title.size=20,n.size=5.5,n.angle=0,n.type=NULL,width=0.7,ylab=NULL,xlab=NULL,zlab=NULL,legend.position='top',legend.direction="horizontal",legend.box=TRUE,legend.size=c(0,10),facet='cols',theme.apa=TRUE) {
    if (position=='both') {
        args = .args(ez.countplot, environment())
        plots = lapply(c('stack','fill'), function(position) .again(ez.countplot, args, position=position))
        return(ggmultiplot(plotlist=plots,cols=1))
    }

    fisher = NULL ; panels = NULL
    if (!any(grepl('[~|]',cmd))) {
        # "x" or c("x1", "x2", "x3")
        vars = vapply(cmd, function(one) .cmd(one,"x",df)$x, '', USE.NAMES=FALSE)
        x = quote(theKey); z = quote(theValue)
        # the values of all variables, not only of the first one
        lvls = lapply(df[vars], function(v) levels(if (is.factor(v)) v else factor(v)))
        lvls = if (all(vapply(df[vars], is.numeric, NA))) as.character(sort(unique(unlist(df[vars])))) else unique(unlist(lvls))
        counts = expr({
            df[!!vars] = lapply(df[!!vars], as.character)
            counts = tidyr::gather(df, 'theKey', 'theValue', dplyr::all_of(!!vars)) %>%
                # keep factor order
                ez.factorder('theKey', ord=!!(if (position=='fill') rev(vars) else vars)) %>%
                ez.factorder('theValue', ord=!!lvls) %>%
                Rez::.count.pct(c('theKey','theValue'), 'theKey')
        })
        if (is.null(xlab)) xlab = ''
    } else {
        v = .cmd(cmd, c("x|z","x|z,a"), df)
        vars = v$vars; x = sym(v$x); z = sym(v$z)
        # percentage within x, and within the panel
        counts = expr({
            !!.plot.factors(df, vars)
            counts = Rez::.count.pct(df, !!vars, !!c(v$a,v$x))
        })
        if (is.null(v$a)) {
            # only available for two factors
            fisher = tryCatch(.p.text(fisher.test(ez.2factor(df[[v$x]]),ez.2factor(df[[v$z]]))$p.value), error=function(e) 'N.A.')
            fisher = sprintf(', p = %s (Fisher)', fisher)
        } else {
            panels = .plot.facet(facet, sym(v$a))
        }
    }
    stack = position=='stack'
    if (is.null(ylab)) ylab = if (stack) 'Count' else 'Percentage'
    if (is.null(n.type)) n.type = if (stack) 'n.pct' else 'pct.n'
    text = sym(paste0(.choice(n.type, c('n','pct','n.pct','pct.n')),'.str'))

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
            !!.plot.legend(legend.position, legend.box, legend.direction, legend.size, zlab) +
            !!(if (theme.apa) expr(theme_apa(title.size=!!title.size)) else expr(theme(plot.title=element_text(size=!!title.size, face='bold'))))
    })
}

#' pie chart of the counts and percentages of a categorical variable
#' @param df a data frame with a row for each case, eg, person
#' \cr         if it is already summary data, use mutate(tidyr::uncount(counter), value = 1) to turn into long format
#' @param cmd name of one column
#' @param start   where the first piece starts, in radians from 12 o'clock, eg, pi/3
#' @param direction   1, clockwise; -1, anticlockwise
#' @param alpha transparency of the pie, 0-1
#' @param n.size font size of the counts and percentages, 0 to hide
#' @param n.type what this text shows: "n" as (5), "pct" as 20\%, "n.pct" as 5 (20\%), "pct.n" as 20\% (5)
#' @param n.angle angle of this text
#' @param ylab  title below the pie. ''=name of the variable
#' @param xlab  title at the left of the pie
#' @param zlab title of the legend. NULL=none, unless legend.size shows it
#' @param legend.position legend position 'top', 'bottom', 'left', 'right', 'none', or a position in the plot c(x,y):
#' \cr         c(0,0) is the "bottom left" and c(1,1) the "top right"
#' @inheritParams ez.barplot
#' @return a ggplot object
#' @examples
#' ez.piechart(MASS::survey, 'Exer')
#' @seealso \code{\link{ez.countplot}}
#' @export
ez.piechart = function(df,cmd,start=0,direction=1,color='color',colors=ez.palette("Default"),alpha=1,n.size=5.5,n.type='pct.n',n.angle=0,ylab='',xlab='',zlab=NULL,legend.position='top',legend.direction="horizontal",legend.box=TRUE,legend.size=c(0,10),theme.apa=TRUE) {
    x = .cmd(cmd, "x", df)$x
    text = sym(paste0(.choice(n.type, c('n','pct','n.pct','pct.n')),'.str'))

    .plot(substitute(df), df, {
        df = ez.dropna(df, !!x)
        !!.plot.factors(df, x)
        counts = Rez::.count.pct(df, !!x)
        ggplot(counts, aes(x='', y=n, fill=!!sym(x))) +
            geom_bar(position=position_fill(reverse=TRUE), stat='identity', alpha=!!alpha, width=1) +
            geom_text(aes(label=!!text, y=n.pos), color='white', size=!!n.size, angle=!!n.angle) +
            !!.plot.fill(color, colors) +
            # note that xylab internally twised because of coord_polar()
            labs(x=!!xlab, y=!!(if (ylab=='') x else ylab), fill=!!zlab) +
            ggtitle(paste0('N = ', nrow(df))) +
            coord_polar(theta='y', start=!!start, direction=!!direction) +
            !!.plot.legend(legend.position, legend.box, legend.direction, legend.size, zlab) +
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

#' histogram or density curve of a continuous variable, also for several groups
#' @param x a data frame, or a vector (cmd is then ignored)
#' @param cmd "x", "x|z", "x|z,a", where x is continuous, z (colors) and a (panels) are discrete. See \link{ez.cmd}
#' @param bins  number of bars (or pass binwidth, the width of a bar in units of x)
#' @param density TRUE draws a density curve (a smoothed histogram, bins is ignored), FALSE a histogram
#' @param xline position of red vertical lines, eg, 2.5 or c(2.5,4). NULL=the mean. Only without groups
#' @param alpha transparency, 0-1
#' @param facet  arrangement of the panels, one of 'cols', 'rows', 'wrap'
#' @param ... passed to \code{\link[ggplot2]{geom_histogram}} or \code{\link[ggplot2]{geom_density}}
#' @param ylab title of the y axis. NULL=count or density
#' @inheritParams ez.barplot
#' @return a ggplot object, which can be changed with +, eg, +scale_y_continuous(limits=c(-5,8),breaks=seq(-5,8,by=2),oob=scales::rescale_none)
#' \cr see http://stackoverflow.com/a/31437048/2292993 for discussion
#' @examples
#' ez.hist(iris, "Sepal.Length", bins=20)
#' ez.hist(iris, "Sepal.Length|Species", density=TRUE)
#' ez.hist(iris$Sepal.Length, bins=20)
#' @seealso \code{\link{ez.violinplot}}, \code{\link{ez.countplot}}, \code{\link{ez.vi}}
#' @export
ez.hist = function(x,cmd,bins=60,density=FALSE,xline=NULL,color='color',colors=ez.palette("Default"),alpha=0.5,ylab=NULL,xlab=NULL,zlab=NULL,legend.position='top',legend.direction="horizontal",legend.box=TRUE,legend.size=c(0,10),xangle=0,vjust=NULL,hjust=NULL,facet='cols',theme.apa=TRUE,...) {
    data = substitute(x)
    if (is.data.frame(x)) {
        df = x
    } else {
        # a vector, named as the caller wrote it
        cmd = make.names(deparse1(data))
        df = stats::setNames(data.frame(x), cmd)
        data = rlang::call2('data.frame', !!!stats::setNames(list(data),cmd))
    }

    v = .cmd(cmd, c("x","x|z","x|z,a"), df)
    vars = v$vars; xx = v$x
    z = if (!is.null(v$z)) sym(v$z)
    if (is.null(z)) {
        if (is.null(xline)) xline = mean(df[[xx]],na.rm=TRUE)
        legend.position = 'none'; zlab = NULL
    } else {
        xline = NULL
    }

    .plot(data, df, {
        df = ez.dropna(df, !!vars)
        !!.plot.factors(df, c(v$z,v$a))
        ggplot(df, aes(x=!!sym(xx), fill=!!z)) +
            !!(if (density) expr(geom_density(alpha=!!alpha, !!!list(...))) else expr(geom_histogram(alpha=!!alpha, bins=!!bins, !!!list(...)))) +
            !!(if (!is.null(z)) .plot.fill(color, colors)) +
            labs(x=!!xlab, y=!!ylab, fill=!!zlab) +
            ggtitle(!!(if (is.null(z)) expr(sprintf('N = %d, M = %.2f', nrow(df), mean(df[[!!xx]]))) else quote(paste0('N = ', nrow(df))))) +
            !!(if (!is.null(xline)) expr(geom_vline(xintercept=!!xline, color='red'))) +
            !!(if (!is.null(xline)) expr(annotate('text', x=!!xline, y=0, label=!!sprintf('%.2f',xline)))) +
            !!(if (!is.null(v$a)) .plot.facet(facet, sym(v$a))) +
            !!.plot.legend(legend.position, legend.box, legend.direction, legend.size, zlab) +
            theme(axis.text.x=element_text(angle=!!xangle, vjust=!!vjust, hjust=!!hjust)) +
            !!(if (theme.apa) expr(theme_apa()))
    })
}
