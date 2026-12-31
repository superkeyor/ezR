# scatter plots

#' scatter plots, correlations and histograms of all pairs of columns in one figure
#' @details Scatter plots are above the diagonal, correlations below it, and a histogram of each column on it.
#' Missing values are left out for each pair of columns.
#' @param x a data frame or matrix
#' @param group name of a column with groups, eg, 'Species', that get different colors. It is not used for the correlations
#' @param histogram TRUE draws histograms on the diagonal, FALSE shows only the names
#' @param smooth whether to draw a smooth (loess) line
#' @param scale whether to make the text of a correlation larger the stronger it is
#' @param density whether to add density curves to the histograms
#' @param ellipses whether to draw correlation ellipses
#' @param digits number of digits of the correlations
#' @param cor.method "pearson", "spearman" or "kendall"
#' @param point.shape shape of the points, see \code{\link[graphics]{pch}}. With group, each one gets another shape
#' @param colors colors of the groups
#' @param lm TRUE draws a straight regression line instead of the smooth line
#' @param cor TRUE shows correlations below the diagonal, FALSE the scatter plots again
#' @param jiggle whether to jitter the points
#' @param factor how much to jitter them (1-5)
#' @param hist.col color of the histograms, eg, cyan, light grey, "#00AFBB"
#' @param show.points FALSE shows only the lines and ellipses
#' @param rug whether to draw small lines for each value under the histograms
#' @param breaks number of bars of the histograms, or a method to find it, see \code{\link{hist}}
#' @param cex.cor size of the text of the correlations. For the size of the points, use cex=
#' @param smoother TRUE shows the density of points as colors instead of the points, slow but pretty for a lot of data
#' @param stars whether to add stars for p: *** < .001, ** < .01, * < .05
#' @param ci whether to draw the confidence band of the line
#' @param alpha 1 - confidence level of the band, eg, .05 for 95\%
#' @param ... passed to \code{\link{pairs}}
#' @return nothing
#' @examples
#' ez.scatterplots(iris, "Species")
#' ez.scatterplots(mtcars[1:4], lm=TRUE, ci=TRUE)
#' @seealso \code{\link{ez.corrmap}}, \code{\link{ez.scatterplot}} for one pair
#' @export
ez.scatterplots = function(x,group=NULL,histogram=TRUE,smooth=TRUE,scale=TRUE,density=TRUE,ellipses=FALSE,digits=2,cor.method="pearson",point.shape=16,colors=ez.palette("Default"),
lm=FALSE,cor=TRUE,jiggle=FALSE,factor=2,hist.col="light grey",show.points=TRUE,rug=TRUE,breaks="Sturges",cex.cor=2,smoother=FALSE,stars=TRUE,ci=FALSE,alpha=.05,...) {
    # modified from psych::pairs.panels https://cran.r-project.org/src/contrib/psych_1.8.12.tar.gz
    # removed wt parameter
    # modified stars
    # added histogram=T/F
    # swapped upper and lower panels
    x = data.frame(x, check.names=FALSE)
    # To show different groups with different colors, use a plot character (pch) between 21 and 25 and then set the background color to vary by group
    bg = 'black'  # color for data point
    if (!is.null(group)) {
        groups = as.factor(x[[group]])
        bg = colors[groups]
        point.shape = 20+as.numeric(groups)
        x[group] = NULL
    }
    # treat character data as numeric
    is.text = vapply(x, is.character, NA)
    x[is.text] = lapply(x[is.text], function(v) as.numeric(as.factor(v)))
    names(x)[is.text] = paste0(names(x)[is.text],"*")

    panel.hist.density = function(x,...) {
        if (!histogram) return(NULL)
        usr = par("usr"); on.exit(par(usr=usr))
        par(usr = c(usr[1:2], 0, 1.5))
        tax = table(x)
        if (length(tax) < 11) {
            # a bar for each value
            at = as.numeric(names(tax)); width = min(diff(at))*(length(tax)-1)/41
            rect(at-width, 0, at+width, tax/max(tax), col=hist.col)
        } else {
            h = hist(x, breaks=breaks, plot=FALSE)
            rect(h$breaks[-length(h$breaks)], 0, h$breaks[-1], h$counts/max(h$counts), col=hist.col)
        }
        if (density) {
            d = try(stats::density(x,na.rm=TRUE,bw="nrd",adjust=1.2), silent=TRUE)
            if (!inherits(d,"try-error")) lines(d$x, d$y/max(d$y))
        }
        if (rug) rug(x)
    }

    panel.cor = function(x, y, ...) {
        usr = par("usr"); on.exit(par(usr=usr))
        par(usr = c(0, 1, 0, 1))
        r = cor(x, y, use="pairwise", method=cor.method)
        txt = format(c(round(r,digits), 0.123456789), digits=digits)[1]
        cex = cex.cor*0.8/max(strwidth("0.12***"),strwidth(txt))
        # https://github.com/braverock/PerformanceAnalytics/blob/master/R/chart.Correlation.R
        # no scale for stars
        if (stars) {
            n = sum(!is.na(x*y)); p = 2*pt(-abs(r*sqrt(n-2)/sqrt(1-r^2)), n-2)
            symp = symnum(p, corr=FALSE, cutpoints=c(0, .001, .01, .05, 1), symbols=c("***","**","*"," "), legend=FALSE)
            text(.98, .8, symp, cex=cex, col=2, adj=1)
        }
        # .25: otherwise they just vanish
        text(0.5, 0.5, txt, cex=if (scale) max(cex*abs(r), .25) else cex)
    }

    # the points with a regression line (lm) or a loess line
    panel.points = function(x, y, pch=par("pch"), ...) {
        center = c(mean(x,na.rm=TRUE), mean(y,na.rm=TRUE)); sds = c(sd(x,na.rm=TRUE), sd(y,na.rm=TRUE))
        r = cor(x, y, use="pairwise", method=cor.method)
        if (jiggle) {
            x = jitter(x,factor=factor)
            y = jitter(y,factor=factor)
        }
        if (smoother) smoothScatter(x,y,add=TRUE,nrpoints=0) else if (show.points) points(x, y, pch=pch, ...)

        ok = is.finite(x) & is.finite(y)
        if (any(ok) && (lm || smooth)) {
            fit = if (lm) stats::lm(y ~ x) else if (ci) loess(y ~ x, degree=1, family="symmetric")
            if (ci) {
                confid = qt(1-alpha/2, sum(ok)-2)   # of the pairs without missing values
                at = data.frame(x=seq(min(x,na.rm=TRUE),max(x,na.rm=TRUE),length.out=47))
                pred = predict(fit, newdata=at, se=TRUE)
                polygon(c(at$x,rev(at$x)), c(pred$fit-confid*pred$se.fit,rev(pred$fit+confid*pred$se.fit)), col=adjustcolor("light grey",alpha.f=0.8), border=NA)
            }
            if (lm) abline(fit, col="red", ...)
            else if (ci) lines(at$x, pred$fit, col="red", ...)
            else lines(stats::lowess(x[ok],y[ok],f=2/3,iter=3), col="red")
        }
        if (ellipses && !is.na(r)) {
            # based upon John Fox's ellipse functions
            angles = (0:51)*2*pi/51
            theta = (if (r<0) -1 else 1)/sqrt(2)
            shape = diag(c(sqrt(1+r),sqrt(1-r))) %*% matrix(c(theta,theta,-theta,theta),ncol=2,byrow=TRUE)
            ellipse = cbind(cos(angles),sin(angles)) %*% shape
            if (show.points) points(center[1],center[2],pch=19,col="red",cex=1.5)  # draw the mean
            lines(ellipse[,1]*sds[1]+center[1], ellipse[,2]*sds[2]+center[2], ...)
        }
    }

    old.par = par(no.readonly = TRUE)
    on.exit(par(old.par))
    pairs(x, diag.panel=panel.hist.density, lower.panel=if (cor) panel.cor else panel.points, upper.panel=panel.points, pch=point.shape, bg=bg, ...)
}

#' scatter plot internal function
#' @param df a data frame
#' @param y name of the outcome
#' @param x name of the predictor
#' @param model one of c('lm', 'lmrob', 'lmRob', 'rlm')
#' @param type 'spartial' or 'partial', whose p is shown
#' @param lost degrees of freedom used by the covariates that x and y are residualized for
#' @param ... passed to \code{\link{ez.lms}}
#' @keywords internal
#' @export
.scatterplot.rnp = function(df, y, x, model, type, lost=0, ...){
    # https://gist.github.com/kdauria/524eade46135f6348140
    # http://stackoverflow.com/a/7549819/2292993
    # http://stackoverflow.com/a/13451587/2292993
    result = ez.lms(df=df,y=y,x=x,model=model,covar = NULL,report=FALSE,plot=FALSE,view=FALSE,...)
    suffix = if (model=="lm") "" else paste0(".",model)
    rvalue = result[[paste0("r.",type,suffix)]]
    nvalue = result[[paste0("n",suffix)]]
    # lost: number of parameters of the covariates that df is a residual of
    pvalue = .residual.p(result[[paste0("p.",type,suffix)]], result[[paste0("dof",suffix)]], lost)
    rvalue = ifelse(abs(rvalue)>=.005, sprintf("%.2f",rvalue), sprintf("%.2e", rvalue))
    # N/A for rlm, do not know how to calculate it yet
    if (model=='rlm') rvalue='N/A'
    pvalue = .p.text(pvalue)
    eq = substitute(italic(r)~"="~rvalue*","~italic(n)~"="~nvalue*","~italic(p)~"="~pvalue,list(rvalue = rvalue,nvalue = nvalue,pvalue = pvalue))
    as.character(as.expression(eq))
}

#' regression line with its 95\% confidence band in a lattice panel, internal function of \code{\link{ez.scatterplot}}
#' @param x,y the values of the panel
#' @param model one of c('lm', 'lmrob', 'lmRob', 'rlm')
#' @param se whether to draw the confidence band
#' @param col color of the line and the band
#' @param ... passed to \code{\link[lattice]{panel.lines}}, eg, lwd, lty
#' @keywords internal
#' @export
.scatterplot.line = function(x, y, model='lm', se=TRUE, col='black', ...) {
    ok = is.finite(x) & is.finite(y)
    if (!any(ok)) return(invisible(NULL))
    d = data.frame(x=as.numeric(x)[ok], y=as.numeric(y)[ok])
    # only as long as the points go, and within the panel
    limits = range(lattice::current.panel.limits()$xlim)
    at = seq(max(limits[1],min(d$x)), min(limits[2],max(d$x)), length.out=100)
    pred = predict(.fit.lm(y~x,d,model), data.frame(x=at), se.fit=se)
    if (se) {
        band = qnorm(.975)*pred$se.fit; pred = pred$fit
        lattice::panel.polygon(c(at,rev(at)), c(pred-band,rev(pred+band)), col=col, alpha=.25, border=NA)
    }
    lattice::panel.lines(at, pred, col=col, ...)
}

# the only panel of the lattice plot p1, with the text strip above it, and then the panels of p2, on the same axes.
# After c.trellis of the package latticeExtra
.join.panels = function(p1, p2, strip) {
    pp = p1
    panels = list(p1$panel, p2$panel)
    pp$panel = function(...) panels[[if (lattice::packet.number()==1) 1 else 2]](...)
    # what p1 and p2 do not share goes to the single panels
    common = Filter(function(name) identical(p1$panel.args.common[[name]],p2$panel.args.common[[name]]), names(p1$panel.args.common))
    args = function(p) lapply(p$panel.args, c, p$panel.args.common[setdiff(names(p$panel.args.common),common)])
    pp$panel.args = c(args(p1), args(p2)); pp$panel.args.common = p1$panel.args.common[common]
    pp$packet.sizes = c(p1$packet.sizes, p2$packet.sizes)
    pp$condlevels = list(c(strip, as.character(p2$condlevels[[1]])))
    pp$index.cond = list(seq_along(pp$condlevels[[1]])); pp$perm.cond = 1
    pp$strip = p2$strip; pp$layout = c(length(pp$condlevels[[1]]), 1)
    # finds the limits for all panels
    update(pp, scales=list(x=list(relation='same'), y=list(relation='same')))
}

#' scatter plot with regression line, r and p, for groups and covariates (lattice)
#' @param df data frame
#' @param cmd "y~x", where y and x are continuous. Covariates and groups are optional, see \link{ez.cmd}:
#' \cr "y~x+a+b": the effects of a and b are removed from x (see \code{\link{ez.zresidize}})
#' \cr "y~x|z": colors for the groups of z, and one regression line for all
#' \cr "y~x||z": a regression line for each group in addition to the one for all
#' \cr "y~x|||z": a panel for each group
#' \cr "y~x||||z": a panel for all, and one for each group
#' @param lmline whether to draw the regression line of all points (with |||, of each panel)
#' @param loess whether to add a smooth line (loess)
#' @param model the regression that is plotted, 'lm' (the usual one, default), or one of the robust 'lmrob', 'lmRob', 'rlm', see \code{\link{ez.lms}}.
#' The printed statistics are for all that are given, and for 'lm'
#' @param type from which variables the covariates are removed: 'spartial' (default) from x only (semi-partial correlation), 'partial' from x and y
#' @param scale with covariates: whether the residuals are z scores
#' @param rp whether to write r, n and p into the plot
#' @param rp.x  horizontal position of this text, 0=left, 1=right
#' @param rp.y  vertical position of this text, 0=bottom, 1=top
#' @param se whether to draw the confidence band of the regression line
#' @param layout number of columns and rows of the panels, c(col,row)
#' @param rp.size  font size of the text with r and p
#' @param line.width width of the regression line
#' @param point.size size of the points
#' @param x.axis.size font size of the x axis text
#' @param y.axis.size font size of the y axis text
#' @param x.lab.size font size of the x axis title
#' @param y.lab.size font size of the y axis title
#' @param title.size font size of the title
#' @param legend.size c(title,text): font size of the title of the legend (0=hide), and of its text and symbols
#' @param line.color color of the regression line of all points. Lines of groups have the colors of the groups
#' @param line.style type of the regression line, see lty in \code{\link{par}}
#' @param loess.color color of the loess line
#' @param loess.width width of the loess line
#' @param loess.style type of the loess line
#' @param point.color color of the points, if there are no groups
#' @param point.shape shape of the points, if there are no groups, see \code{\link[graphics]{pch}}
#' @param point.alpha  transparency of the points, 0-1. Reduce it if many points overlap
#' @param colors colors of the groups
#' @param shapes point shapes of the groups
#' @param ylab  title of the y axis. NULL=name of the variable
#' @param xlab  title of the x axis. NULL=name of the variable
#' @param xbreaks numbers on the x axis, eg, seq(from=95, by=0.25, to=97). NULL=automatic
#' @param ybreaks like xbreaks
#' @param xlimits both ends of the x axis, eg, c(0,1). NULL=automatic
#' @param ylimits like xlimits
#' @param title title of the plot
#' @param zlab  title of the legend, only if there are groups. NULL=none, unless legend.size shows it
#' @param legend.box  whether to draw a box around the legend
#' @param legend.position  "top", "bottom", "left", "right", 'none', or a position in the plot c(x,y): c(0,0) is the "bottom left" and c(1,1) the "top right"
#' @param legend.direction  "horizontal" or "vertical"
#' @param hack TRUE draws a plot for each model, all in one figure
#' @param print2scr print the statistics (in APA format)
#' @param ... passed to \code{\link[lattice]{xyplot}}. E.g.,
#' \cr jitter.x=TRUE, jitter.y=TRUE, factor=1, amount=NULL see \code{\link[base]{jitter}}
#' \cr index.cond=list(c(3,2,1)) for another order of the panels
#' @return a lattice plot, can use update() to change the plot, e.g., pp=update(pp,scales=list(y=list(at=ybreaks)))
#' @examples
#' ez.scatterplot(iris, "Sepal.Length~Petal.Length")
#' ez.scatterplot(iris, "Sepal.Length~Petal.Length+Petal.Width", model="lm")    # with a covariate
#' ez.scatterplot(iris, "Sepal.Length~Petal.Length||Species", model="lm")
#' ez.scatterplot(iris, "Sepal.Length~Petal.Length|||Species", model="lm")
#' @seealso \code{\link{ez.scatterplot2}} with ggplot2, \code{\link{ez.lms}} for the statistics, \code{\link{ez.scatterplots}} for many pairs
#' @export
ez.scatterplot = function(df,cmd,lmline=TRUE,loess=FALSE,model=c('lm', 'lmrob', 'lmRob', 'rlm'),type=c('spartial','partial'),scale=FALSE,rp=TRUE,rp.x=0.025,rp.y=0.05,se=TRUE,layout=NULL,
    rp.size=14,line.width=3,point.size=14,x.axis.size=16,y.axis.size=16,x.lab.size=18,y.lab.size=18,title.size=20,legend.size=c(0,14),
    line.color='#BE1B22',line.style=1,
    loess.color='dark grey',loess.width=3,loess.style=2,
    point.color='#0086B8',point.shape=16,point.alpha=0.90,
    colors=ez.palette("Default"),shapes=c(16,17,15,3,7,8,0:2,4:6,9:14),
    ylab=NULL,xlab=NULL,xbreaks=NULL,ybreaks=NULL,xlimits=NULL,ylimits=NULL,
    title=NULL,
    zlab=NULL,legend.box=FALSE,legend.position='top',legend.direction="horizontal",hack=FALSE,print2scr=TRUE,...){
    args = .args(ez.scatterplot, environment(), ...)
    again = function(...) .again(ez.scatterplot, args, ...)
    v = .cmd(cmd, .cmd.regression(4), df)

    if (length(model)>1 & hack){
        out = lapply(stats::setNames(model,model), function(m) again(model=m, title=m, hack=FALSE))
        multiplot(plotlist=out,title=if (is.null(title)) '' else title)
        return(invisible(out))
    }

    if (v$bars==4){
        p1 = again(cmd=gsub("||||","|",cmd,fixed=TRUE), print2scr=FALSE)
        p2 = again(cmd=gsub("||||","|||",cmd,fixed=TRUE))
        pp = .join.panels(p1, p2, paste0(p2$condlevels[[1]],collapse='+'))
        if (!is.null(layout)) pp$layout = layout
        # fix scale limits and breaks
        if (!is.null(xlimits)){pp=update(pp,scales=list(x=list(limits=xlimits)))}
        if (!is.null(xbreaks)){pp=update(pp,scales=list(x=list(at=xbreaks)))}
        if (!is.null(ylimits)){pp=update(pp,scales=list(y=list(limits=ylimits)))}
        if (!is.null(ybreaks)){pp=update(pp,scales=list(y=list(at=ybreaks)))}
        return(pp)
    }

    if (print2scr) {ez.lms(df,cmd,report=TRUE,model=model,view=FALSE,plot=FALSE,error=TRUE)}
    model = match.arg(model)              ; type = match.arg(type)

    # sizes are relative to the default text size
    bt = trellis.par.get("fontsize")$text
    if (!is.null(zlab) && legend.size[1]==0) legend.size[1] = legend.size[2]    # change default legend title size 0
    legend.size = legend.size/bt

    # y~x, or grouped by z: y~x|z (one regression line), y~x||z (lines overlaid), y~x|||z (a panel each), all with optional covariates +a+b
    bars = v$bars; vars = v$vars; y = v$y; x = v$x; z = v$z; covar = v$covar
    lost = .covar.parameters(df, c(y,x,z), covar)
    form = if (bars==3) expr(!!sym(y) ~ !!sym(x) | !!sym(z)) else expr(!!sym(y) ~ !!sym(x))

    key = NULL
    if (!is.null(z)) {
        n = nlevels(ez.factordrop(ez.2factor(ez.dropna(df,vars,print2scr=FALSE),z),z)[[z]])
        point.shape = shapes[1:n]; point.color = colors[1:n]
        if (bars==3 && is.null(layout)) layout = c(n,1)
        key = expr(list(
            fontfamily=RMN, text=list(levels(df[[!!z]]), cex=!!legend.size[2]), border=!!legend.box,
            !!!(if (is.character(legend.position)) list(space=legend.position) else list(corner=legend.position)),
            title=!!(if (is.null(zlab)) z else zlab), cex.title=!!legend.size[1],
            points=list(pch=!!point.shape, col=!!point.color, cex=!!legend.size[2]),
            columns=!!(if (legend.direction=='vertical') 1 else n)
        ))
    }
    if (bars!=3) layout = NULL

    # pieces of the panel. do not add ... to .scatterplot.line, panel.loess
    residized = if (length(covar)) expr(ez.zresidize(!!(if (bars==3) quote(.) else quote(df)), !!(if (type=='partial') c(y,x) else x), !!covar, model=!!model, scale=!!scale))
    # separate panels are separate models, as in ez.lms(by=)
    if (length(covar)) residized = if (bars==3) expr({
        df = dplyr::group_by(df, !!sym(z)) %>% dplyr::do(!!residized) %>% dplyr::ungroup() %>% data.frame()
    }) else expr({df = !!residized})
    values = function(data) if (rp) expr(grid::grid.text(parse(text=Rez::.scatterplot.rnp(!!data, !!y, !!x, model=!!model, type=!!type, !!!(if (lost>0) list(lost=lost)))),
        x=grid::unit(!!rp.x,'npc'), y=grid::unit(!!rp.y,'npc'), gp=grid::gpar(cex=!!(rp.size/bt), fontfamily=RMN), just=c('left','bottom')))
    smooth = function(col) expr(Rez::.scatterplot.line(x, y, model=!!model, se=!!se, lwd=!!line.width, lty=!!line.style, col=!!col))
    local = function(col) if (loess) expr(lattice::panel.loess(x, y, col.line=!!col, lwd=!!loess.width, lty=!!loess.style))
    groups = function(...) expr(lattice::panel.superpose(x, y, ..., panel.groups=function(x, y, ..., col) {!!!.compact(list(...))}))
    col = quote(col)
    overall = list(quote(lattice::panel.xyplot(x, y, ...)), values(quote(df)), if (lmline) smooth(line.color), local(loess.color))
    panel = switch(as.character(bars),
        # cross groups, then separate groups. panel.groups gets col from ... of panel.superpose()
        '2' = c(overall, groups(smooth(col), local(col))),
        '3' = list(groups(quote(lattice::panel.xyplot(x, y, ..., col=col)), values(expr(stats::setNames(data.frame(x,y), !!c(x,y)))), if (lmline) smooth(col), local(col))),
        overall)

    # the essence is: disable as many defaults as possible, and call panel with or without panel.superpose(panel.groups))
    # pass any additional parameters to xyplot(... )
    .plot(substitute(df), df, {
        df = ez.dropna(df, !!vars)
        !!residized
        !!(if (!is.null(z)) expr({df = ez.2factor(df, !!z) %>% ez.factordrop(!!z)}))
        lattice::xyplot(!!form, df, grid=FALSE, type='p', cex=!!(point.size/bt), alpha=!!point.alpha, pch=!!point.shape, col=!!point.color,
            ylab=list(!!(if (is.null(ylab)) y else ylab), cex=!!(y.lab.size/bt), fontfamily=RMN), xlab=list(!!(if (is.null(xlab)) x else xlab), cex=!!(x.lab.size/bt), fontfamily=RMN),
            main=list(!!(if (is.null(title)) '' else title), cex=!!(title.size/bt), fontfamily=RMN),
            par.settings=list(strip.background=list(col='#D9D9D9'), strip.border=list(col='black'), grid.pars=list(fontfamily=RMN)),
            par.strip.text=list(cex=!!legend.size[2], fontfamily=RMN),
            scales=list(
                x=list(cex=!!(x.axis.size/bt), fontfamily=RMN, rot=0, alternating=1, tck=c(1,0), at=!!xbreaks, limits=!!xlimits),
                y=list(cex=!!(y.axis.size/bt), fontfamily=RMN, rot=0, alternating=1, tck=c(1,0), at=!!ybreaks, limits=!!ylimits)
            ),
            groups=!!(if (!is.null(z)) sym(z)), key=!!key, layout=!!layout,
            panel=function(x, y, ...) {!!!.compact(panel)}, as.table=TRUE, !!!list(...)
        )
    })
}

#' scatter plot with regression line, r and p, for groups and covariates (ggplot2)
#' @param df data frame
#' @param cmd "y~x", where y and x are continuous. Covariates and groups are optional, see \link{ez.cmd}:
#' \cr "y~x+a+b": the effects of a and b are removed from x (see \code{\link{ez.zresidize}})
#' \cr "y~x|z": colors for the groups of z, and one regression line for all
#' \cr "y~x||z": a regression line for each group, and p of the interaction (whether the slopes differ)
#' \cr "y~x|||z": a list with a plot for each group, see the examples
#' @param rp.size  font size of the text with r and p
#' @param rp.x  horizontal position of this text (its center), 0=left, 1=right
#' @param rp.y  vertical position of this text (its center), 0=bottom, 1=top
#' @param shapes point shapes of the groups
#' @param line.color color of the regression line of all points. Lines of groups have the colors of the groups
#' @param point.color color of the points, if there are no groups
#' @param point.shape shape of the points, if there are no groups, see \code{\link[graphics]{pch}}
#' @param point.alpha  transparency of the points, 0-1. Reduce it if many points overlap
#' @param point.size size of the points
#' @param point.jitter.x how much the points are spread horizontally, e.g., 0.1. 0=not at all
#' @param point.jitter.y how much the points are spread vertically
#' @param rug.size width of the rug lines
#' @param title title of the plot
#' @param xlimits both ends of the x axis, e.g., c(0,1). NULL=automatic
#' @param ylimits both ends of the y axis. NULL=automatic
#' @param zlab  title of the legend, only if there are groups. NULL=none, unless legend.size shows it
#' @param legend.position  legend position 'top', 'bottom', 'left', 'right', 'none', or a position in the plot c(x,y):
#' \cr         c(0,0) is the "bottom left" and c(1,1) the "top right"
#' @param rp whether to write r, n and p into the plot
#' @param se whether to draw the confidence band of the regression line
#' @param rug whether to draw a small line at the edge of the plot for each value
#' @param ellipse whether to draw confidence ellipses, by \code{\link[ggplot2]{stat_ellipse}}
#' @param colors colors of the groups, see \code{\link{ez.palette}}
#' @inheritParams ez.barplot
#' @return a ggplot object, for "|||" a list of them, invisibly
#' @examples
#' ez.scatterplot2(iris, "Sepal.Length~Petal.Length")
#' ez.scatterplot2(iris, "Sepal.Length~Petal.Length+Petal.Width")    # Petal.Width is a covariate
#' ez.scatterplot2(iris, "Sepal.Length~Petal.Length||Species")
#' plots = ez.scatterplot2(iris, "Sepal.Length~Petal.Length|||Species")
#' ggmultiplot(plotlist=plots, cols=3)
#' @seealso \code{\link{ez.scatterplot}} with lattice and robust models, \code{\link{ez.lms}}, \code{\link{ez.scatterplots}} for many pairs
#' @export
ez.scatterplot2 = function(df,cmd,rp.size=5,rp.x=0.25,rp.y=0.99,colors=ez.palette("Default"),shapes=c(16,17,15,3,7,8,0:2,4:6,9:14),line.color='#BE1B22',point.color='#0086B8',point.shape=16,point.alpha=0.95,point.size=3,point.jitter.x=0,point.jitter.y=0,rug.size=0.25,title=NULL,ylab=NULL,xlab=NULL,xlimits=NULL,ylimits=NULL,zlab=NULL,legend.position='top',legend.direction="horizontal",legend.box=TRUE,legend.size=c(0,10),rp=TRUE,se=TRUE,rug=FALSE,ellipse=FALSE,theme.apa=TRUE){
    v = .cmd(cmd, .cmd.regression(3), df)
    if (v$bars==3) {
        # a plot for each level of z
        args = .args(ez.scatterplot2, environment())
        cmd = sub("[|]{3}.*", "", cmd)
        lvls = levels(factor(df[[v$z]]))
        pplist = lapply(seq_along(lvls), function(i) {
            level = df[[v$z]] %in% lvls[i]
            .again(ez.scatterplot2, args, df=df[level,], cmd=cmd, line.color=colors[i], point.color=colors[i], point.shape=shapes[i])
        })
        ez.pprint('an invisible plotlist returned, call ggmultiplot(plotlist)')
        return(invisible(pplist))
    }

    # y~x, y~x|z (one regression line), y~x||z (a line for each z), all with optional covariates +a+b
    lines = v$bars==2
    vars = v$vars; y = sym(v$y); x = sym(v$x); covar = v$covar
    zz = v$z
    z = if (!is.null(zz)) sym(zz)
    lost = .covar.parameters(df, vars, covar)*(if (lines) length(unique(ez.dropna(df,vars,print2scr=FALSE)[[zz]])) else 1)
    residized = if (length(covar) && lines) expr({
        df = dplyr::group_by(df, !!z) %>% dplyr::do(ez.zresidize(., !!v$x, !!covar, model='lm', scale=TRUE)) %>% dplyr::ungroup() %>% data.frame()
    }) else if (length(covar)) expr({
        df = ez.zresidize(df, !!v$x, !!covar, model='lm', scale=TRUE)
    })
    # position of the r and p values, a share of the axis
    at = function(var, limits, share) {
        if (is.null(limits)) expr(min(df[[!!var]]) + diff(range(df[[!!var]]))*!!share) else limits[1] + diff(limits)*share
    }
    if (is.null(z)) {zlab = NULL; legend.position = 'none'}

    .plot(substitute(df), df, {
        df = ez.dropna(df, !!vars)
        !!(if (!is.null(z)) expr({df = ez.2factor(df, !!zz)}))
        !!residized
        ggplot(df, aes(x=!!x, y=!!y)) +
            !!(if (!is.null(xlimits)) expr(scale_x_continuous(limits=!!xlimits))) +
            !!(if (!is.null(ylimits)) expr(scale_y_continuous(limits=!!ylimits))) +
            geom_point(aes(color=!!z, shape=!!z), alpha=!!point.alpha, size=!!point.size, color=!!(if (is.null(z)) point.color), shape=!!(if (is.null(z)) point.shape), position=position_jitter(width=!!point.jitter.x, height=!!point.jitter.y)) +
            # http://stackoverflow.com/a/27959418/2292993
            !!(if (rp) expr(annotate('label', family=RMN, size=!!rp.size, x=!!at(v$x,xlimits,rp.x), y=!!at(v$y,ylimits,rp.y), label=Rez::.scatterplot2.rnp(df, !!v$y, !!v$x, !!(if (lines) zz), !!!(if (lost>0) list(lost=lost))), parse=TRUE))) +
            geom_smooth(aes(color=!!(if (lines) z)), method=lm, se=!!se, color=!!(if (!lines) line.color)) +
            !!(if (rug) expr(geom_rug(aes(color=!!z), sides='tr', position='jitter', linewidth=!!rug.size))) +
            !!(if (ellipse) expr(stat_ellipse(aes(color=!!z), type='norm'))) +
            !!(if (!is.null(z)) expr(scale_color_manual(values=!!colors))) +
            !!(if (!is.null(z)) expr(scale_shape_manual(values=!!shapes))) +
            labs(title=!!title, x=!!xlab, y=!!ylab, color=!!zlab, shape=!!zlab) +
            !!.plot.legend(legend.position, legend.box, legend.direction, legend.size, zlab) +
            !!(if (theme.apa) expr(theme_apa()))
    })
}

#' r, n and p of y~x as a plotmath label, for the recorded code of plots. With z: r in each group and p of the interaction
#' @param df a data frame
#' @param y,x,z names of columns
#' @param lost degrees of freedom used by the covariates that x is residualized for
#' @keywords internal
#' @export
.scatterplot2.rnp = function(df, y, x, z=NULL, lost=0) {
    short = function(text) sub("^([-]?)0\\.", "\\1.", text)
    r.text = function(r) short(sprintf(if (abs(r)>=.005) "%.2f" else "%.2e", r))
    r = function(d) cor(d[[x]], d[[y]])
    # lost: number of parameters of the covariates that x is a residual of
    p = function(terms, row) {
        m = lm(reformulate(terms, as.name(y)), df); sm = anova(m)
        short(.p.text(.residual.p(sm[row,5], m$df.residual, lost, sm[row,1])))
    }
    name = function(v) sprintf("`%s`", v)
    eq = if (is.null(z)) {
        substitute(italic(r)~"="~rvalue*","~italic(n)~"="~nvalue*","~italic(p)~"="~pvalue,
            list(rvalue=r.text(r(df)), nvalue=nrow(df), pvalue=p(name(x),1)))
    } else {
        rvalue = vapply(split(df, df[[z]], drop=TRUE), function(d) r.text(r(d)), "")
        substitute(italic(r[levs])~"="~rvalue*","~italic(p)~"="~pvalue,
            list(levs=paste0("(", paste(names(rvalue),collapse=", "), ")"), rvalue=paste0("(", paste(rvalue,collapse=", "), ")"), pvalue=p(paste(name(x),name(z),sep="*"),3)))
    }
    as.character(as.expression(eq))
}
