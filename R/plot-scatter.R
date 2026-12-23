# scatter plots

#' corrmap with scatterplot
#' @param x a data.frame or matrix (pairwise deletion for NA)
#' @param group factor col name, eg 'Species', to show different groups with different colors in scatterplot. This col will be excluded in the calcuation of r and scatterplot
#' @param histogram Plot the middle diagonal histogram or show only variable name
#' @param smooth TRUE draws loess smooths
#' @param scale  TRUE scales the correlation font by the size of the absolute correlation.
#' @param density TRUE shows the density plots as well as histograms
#' @param ellipses TRUE draws correlation ellipses
#' @param digits  the number of digits to show
#' @param cor.method method parameter for the correlation ("pearson","spearman","kendall")
#' @param point.shape The plot character (defaults to 16 which is a '.').
#' @param colors colors of the groups
#' @param lm Plot the linear fit rather than the LOESS smoothed fits.
#' @param cor If plotting regressions, should correlations be reported?
#' @param jiggle Should the points be jittered before plotting?
#' @param factor factor for jittering (1-5)
#' @param hist.col What color should the histogram on the diagonal be? eg, cyan, light grey, "#00AFBB"
#' @param show.points If FALSE, do not show the data points, just the data ellipses and smoothed functions
#' @param rug if TRUE (default) draw a rug under the histogram, if FALSE, don't draw the rug
#' @param breaks If specified, allows control for the number of breaks in the histogram (see the hist function)
#' @param cex.cor If this is specified, this will change the size of the text in the correlations. this allows one to also change the size of the points in the plot by specifying the normal cex values. If just specifying cex, it will change the character size, if cex.cor is specified, then cex will function to change the point size.
#' @param smoother If TRUE, then smooth.scatter the data points  -- slow but pretty with lots of subjects
#' @param stars For those people who like to show the significance of correlations by using magic astricks, set stars=TRUE p-values(0, 0.001, 0.01, 0.05, 1) <=> symbols("***", "**", "*", ".", " ")
#' @param ci Draw confidence intervals for the linear model or for the loess fit, defaults to ci=FALSE. If confidence intervals are not drawn, the fitting function is lowess.
#' @param alpha The alpha level for the confidence regions, defaults to .05
#' @param ... other options for pairs
#' @export
ez.scatterplots = function(x,group=NULL,histogram=TRUE,smooth=TRUE,scale=TRUE,density=TRUE,ellipses=FALSE,digits=2,cor.method="pearson",point.shape=16,colors=ez.palette("Zhu"),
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
    confid = qt(1-alpha/2, nrow(x)-2)   # used in finding confidence intervals for regressions and loess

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

#' scatter plot internal function
#' @param form a formula
#' @param data a data frame
#' @param model one of c('lm', 'lmrob', 'lmRob', 'rlm')
#' @keywords internal
#' @export
.scatterplot.ablinemethod = function(form,data,model){
    # for latticeExtra::panel.smoother(method), it has se, proper line range
    # better than panel.abline
    # this function has to be exported, cannot be found within scatterplot function, maybe because
    # the do.call() in latticeExtra::panel.smoother
    .fit.lm(form,data,model)
}

#' scatter plot with lattice
#' @param df data frame
#' @param cmd like "y~x+a+b", "y~x+a+b|z", "y~x+a+b||z", "y~x+a+b|||z"where y x are continous, z discrete (| one regression line, || multiple regression lines by levels of z--gives interaction p value), +a+b optional for covariates residualization
#' \cr y~x+a+b|||z plots separated by z groups, y~x+a+b||||z plots with and without z grouping
#' @param lmline T/R lmline (for all data points), particularlly useful when separate lines are plotted for each group
#' @param loess T/R adds a loess fit (uses panel.loess, the same as type = c("smooth"))
#' @param model one of c('lm', 'lmrob', 'lmRob', 'rlm'), robustbase::lmrob--MM-type Estimators; robust::lmRob--automatically chooses an appropriate algorithm. one or more, 'lm' will always be included internally, even if not specified
#' @param type one of c('partial','spartial'), or c('p','sp'), plot partial or semi-partial correlation. Only applicable when covar exists
#' @param scale when having covariates, z transform residuals
#' @param rp show r (signed) and p values
#' @param rp.x  r p values x position (0-1, relative to top left, big-->right), ignored if rp=FALSE.
#' @param rp.y  r p values y position (0-1, relative to top left, big-->up), ignored if rp=FALSE.
#' @param se standard error of linear regression line
#' @param layout number of columns and rows of the panels, c(col,row)
#' @param rp.size  r p values font size, ignored if rp=FALSE
#' @param line.width width of the regression line
#' @param point.size if less point, one can increase size
#' @param x.axis.size font size of the x axis text
#' @param y.axis.size font size of the y axis text
#' @param x.lab.size font size of the x axis title
#' @param y.lab.size font size of the y axis title
#' @param title.size font size of the title
#' @param legend.size c(0,12) the first number 0 controls the legend title, 0=hide; the second number controls legend.key.size, legend.text
#' @param line.color only applicable when not auto varied, regression line color.
#' @param line.style type of the regression line, see lty in \code{\link{par}}
#' @param loess.color color of the loess line
#' @param loess.width width of the loess line
#' @param loess.style type of the loess line
#' @param point.color only applicable when not auto varied
#' @param point.shape only applicable when not auto varied
#' @param point.alpha  if overplot for points, one can reduce alpha
#' @param colors colors of the groups
#' @param shapes point shapes of the groups
#' @param ylab  y label. NULL
#' @param xlab  x label. NULL
#' @param xbreaks seq(from=95, by=0.25, to=97). xbreaks does not require xlimits set
#' @param ybreaks like xbreaks
#' @param xlimits c(0,1). xlimits does not require xbreaks set
#' @param ylimits like xlimits
#' @param title title of the plot
#' @param zlab  z legend label/title, only applicable when there is z provided. NULL
#' @param legend.box  box of legend, T or F
#' @param legend.position  legend position 'none' (I think this is not natively supported, but works) "left", "right", "top", and "bottom"
#' \cr    c(x,y,two-element fractional numeric vector)     c(0,0) corresponds to the "bottom left" and c(1,1) corresponds to the "top right" position, but within the plot box.
#' @param legend.direction  horizontal or vertical
#' @param hack T/F if more than 1 model specified, plot all in one plot
#' @param print2scr print the statistics (in APA format)
#' @param ... other parameters passed to \code{\link[lattice]{xyplot}}. E.g.,
#' \cr jitter.x=T, jitter.y=T, factor=1, amount=NULL see \code{\link[base]{jitter}}
#' \cr layout=c(col,row)--a bit weird. lattice orders panels from the bottom up.
#' To get what you want either use as.table = TRUE or reverse the ordering in index.cond. eg, as.table=F, index.cond=list(c(3,2,1))
#' @return a lattice plot, can use update() to change the plot, e.g., pp=update(pp,scales=list(y=list(at=ybreaks)))
#' @note specify auto through param colors, shapes
#' @export
ez.scatterplot = function(df,cmd,lmline=TRUE,loess=FALSE,model=c('lm', 'lmrob', 'lmRob', 'rlm'),type=c('spartial','partial'),scale=FALSE,rp=TRUE,rp.x=0.025,rp.y=0.05,se=TRUE,layout=NULL,
    rp.size=14,line.width=3,point.size=14,x.axis.size=16,y.axis.size=16,x.lab.size=18,y.lab.size=18,title.size=20,legend.size=c(0,14),
    line.color='#BE1B22',line.style=1,
    loess.color='dark grey',loess.width=3,loess.style=2,
    point.color='#0086B8',point.shape=16,point.alpha=0.90,
    colors=ez.palette("Zhu"),shapes=c(16,17,15,3,7,8),
    ylab=NULL,xlab=NULL,xbreaks=NULL,ybreaks=NULL,xlimits=NULL,ylimits=NULL,
    title=NULL,
    zlab=NULL,legend.box=FALSE,legend.position='top',legend.direction="horizontal",hack=FALSE,print2scr=TRUE,...){
    args = .args(ez.scatterplot, environment(), ...)
    again = function(...) .again(ez.scatterplot, args, ...)

    if (length(model)>1 & hack){
        out = lapply(stats::setNames(model,model), function(m) again(model=m, title=m, hack=FALSE))
        multiplot(plotlist=out,title=if (is.null(title)) '' else title)
        return(invisible(out))
    }

    if (grepl("||||",cmd,fixed=TRUE)){
        p1 = again(cmd=gsub("||||","|",cmd,fixed=TRUE), print2scr=FALSE)
        p2 = again(cmd=gsub("||||","|||",cmd,fixed=TRUE))
        p1strip = paste0(p2$condlevels[[1]],collapse='+')
        # c.trellis returns a new trellis object.
        # http://latticeextra.r-forge.r-project.org/man/c.trellis.html
        pp = do.call(c, c(stats::setNames(list(p1),p1strip), list(p2,x.same=TRUE,y.same=TRUE,layout=c(dim(p1)+dim(p2),1))))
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
    bars = max(0, attr(regexpr("\\|+",cmd),"match.length"))
    vars = .plot.vars(cmd,2:99,'[~+| ]+')
    y = vars[1]; x = vars[2]; z = if (bars>0) vars[length(vars)]
    covar = setdiff(vars[-(1:2)], z)
    lost = .covar.parameters(df, c(y,x,z), covar)
    form = if (bars==3) expr(!!sym(y) ~ !!sym(x) | !!sym(z)) else expr(!!sym(y) ~ !!sym(x))

    key = NULL
    if (!is.null(z)) {
        n = nlevels(ez.factorelevel(ez.2factor(ez.dropna(df,vars,print2scr=FALSE),z),z)[[z]])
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

    # pieces of the panel. do not add ... to panel.smoother, panel.loess
    # panel.smoother ignores col.line, but accepts col
    residized = if (length(covar)) expr(ez.zresidize(!!(if (bars==3) quote(.) else quote(df)), !!(if (type=='partial') c(y,x) else x), !!covar, model=!!model, scale=!!scale))
    # separate panels are separate models, as in ez.lms(by=)
    if (length(covar)) residized = if (bars==3) expr({
        df = dplyr::group_by(df, !!sym(z)) %>% dplyr::do(!!residized) %>% dplyr::ungroup() %>% data.frame()
    }) else expr({df = !!residized})
    values = function(data) if (rp) expr(grid::grid.text(parse(text=ezR:::.scatterplot.rnp(!!data, !!y, !!x, model=!!model, type=!!type, !!!(if (lost>0) list(lost=lost)))),
        x=grid::unit(!!rp.x,'npc'), y=grid::unit(!!rp.y,'npc'), gp=grid::gpar(cex=!!(rp.size/bt), fontfamily=RMN), just=c('left','bottom')))
    smooth = function(col, se.col=NULL) expr(latticeExtra::panel.smoother(x, y, method=ezR::.scatterplot.ablinemethod, model=!!model, se=!!se, lwd=!!line.width, lty=!!line.style, col=!!col, col.se=!!se.col))
    local = function(col) if (loess) expr(lattice::panel.loess(x, y, col.line=!!col, lwd=!!loess.width, lty=!!loess.style))
    groups = function(...) expr(lattice::panel.superpose(x, y, ..., panel.groups=function(x, y, ..., col) {!!!.compact(list(...))}))
    col = quote(col)
    overall = list(quote(lattice::panel.xyplot(x, y, ...)), values(quote(df)), if (lmline) smooth(line.color), local(loess.color))
    panel = switch(as.character(bars),
        # cross groups, then separate groups. panel.groups gets col from ... of panel.superpose()
        '2' = c(overall, groups(smooth(col,col), local(col))),
        '3' = list(groups(quote(lattice::panel.xyplot(x, y, ..., col=col)), values(expr(stats::setNames(data.frame(x,y), !!c(x,y)))), if (lmline) smooth(col,col), local(col))),
        overall)

    # the essence is: disable as many defaults as possible, and call panel with or without panel.superpose(panel.groups))
    # pass any additional parameters to xyplot(... )
    .plot(substitute(df), df, {
        df = ez.dropna(df, !!vars)
        !!residized
        !!(if (!is.null(z)) expr({df = ez.2factor(df, !!z) %>% ez.factorelevel(!!z)}))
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

#' scatter plot with ggplot
#' @param df data frame
#' @param cmd like "y~x+a+b", "y~x+a+b|z", "y~x+a+b||z", "y~x+a+b|||z"where y x are continous, z discrete (| one regression line, || multiple regression lines by levels of z--gives interaction p value), +a+b optional for covariates residualization
#' \cr y~x+a+b|||z an invisible plotlist returned, call ggmultiplot(plotlist)
#' @param rp.size  r p values font size, ignored if rp=FALSE
#' @param rp.x  r p values x position (0-1, relative to top left, big-->right), ignored if rp=FALSE. Internally, convert to geom_label(x,y) where x,y refers to actually x,y axis value
#' @param rp.y  r p values y position (0-1, relative to top left, big-->bottom), ignored if rp=FALSE
#' @param shapes point shapes of the groups
#' @param line.color only applicable when y~x and y~x|z (ie, not auto varied with aes()), regression line color
#' @param point.color only applicable when y~x (ie, not auto varied with aes()). for auto ones, use scale_*_*
#' @param point.shape only applicable when y~x (ie, not auto varied with aes()). for auto ones, use scale_*_*
#' @param point.alpha  if overplot for points, reduce alpha
#' @param point.size if less point, increase size
#' @param point.jitter.x 0=no jitter,e.g., 0.1
#' @param point.jitter.y 0=no jitter,e.g., 0.1
#' @param rug.size rug size
#' @param title title of the plot
#' @param xlimits e.g., c(0,1)
#' @param ylimits e.g., c(0,1)
#' @param zlab  z/fill/legend label, only applicable when there is z provided NULL
#' @param legend.position  legend position 'top', 'bottom', 'left', 'right', 'none', c(x,y,two-element numeric vector)
#' \cr         c(0,0) corresponds to the "bottom left" and c(1,1) corresponds to the "top right" position.
#' @param rp show r (signed) and p values
#' @param se standard error of linear regression line
#' @param rug marginal rug indicating univariate distribution
#' @param ellipse draw confidence ellipses, powered by stat_ellipse()
#' @inheritParams ez.barplot
#' @return a ggplot object (+theme_apa() to get apa format plot)
#' @export
ez.scatterplot2 = function(df,cmd,rp.size=5,rp.x=0.25,rp.y=0.99,colors=ez.palette("Zhu"),shapes=c(16,17,15,3,7,8),line.color='#BE1B22',point.color='#0086B8',point.shape=16,point.alpha=0.95,point.size=3,point.jitter.x=0,point.jitter.y=0,rug.size=0.25,title=NULL,ylab=NULL,xlab=NULL,xlimits=NULL,ylimits=NULL,zlab=NULL,legend.position='top',legend.direction="horizontal",legend.box=TRUE,legend.size=c(0,10),rp=TRUE,se=TRUE,rug=FALSE,ellipse=FALSE,theme.apa=TRUE){
    if (grepl("|||",cmd,fixed=TRUE)) {
        # a plot for each level of z
        args = .args(ez.scatterplot2, environment())
        tmp = trimws(strsplit(cmd,"|||",fixed=TRUE)[[1]])
        lvls = levels(factor(df[[tmp[2]]]))
        pplist = lapply(seq_along(lvls), function(i) {
            level = df[[tmp[2]]] %in% lvls[i]
            .again(ez.scatterplot2, args, df=df[level,], cmd=tmp[1], line.color=colors[i], point.color=colors[i], point.shape=shapes[i])
        })
        ez.pprint('an invisible plotlist returned, call ggmultiplot(plotlist)')
        return(invisible(pplist))
    }

    # y~x, y~x|z (one regression line), y~x||z (a line for each z), all with optional covariates +a+b
    vars = .plot.vars(cmd, 2:99, '[~+| ]+')
    lines = grepl("||",cmd,fixed=TRUE)
    y = sym(vars[1]); x = sym(vars[2])
    zz = if (grepl("|",cmd,fixed=TRUE)) vars[length(vars)]
    z = if (!is.null(zz)) sym(zz)
    covar = setdiff(vars[-(1:2)], zz)
    lost = .covar.parameters(df, vars, covar)*(if (lines) length(unique(ez.dropna(df,vars,print2scr=FALSE)[[zz]])) else 1)
    residized = if (length(covar) && lines) expr({
        df = dplyr::group_by(df, !!z) %>% dplyr::do(ez.zresidize(., !!vars[2], !!covar, model='lm', scale=TRUE)) %>% dplyr::ungroup() %>% data.frame()
    }) else if (length(covar)) expr({
        df = ez.zresidize(df, !!vars[2], !!covar, model='lm', scale=TRUE)
    })
    # position of the r and p values, a share of the axis
    at = function(var, limits, share) {
        if (is.null(limits)) expr(min(df[[!!var]]) + diff(range(df[[!!var]]))*!!share) else limits[1] + diff(limits)*share
    }
    if (!is.null(zlab) && legend.size[1]==0) legend.size[1] = 10    # change default legend title size 0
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
            !!(if (rp) expr(annotate('label', family=RMN, size=!!rp.size, x=!!at(vars[2],xlimits,rp.x), y=!!at(vars[1],ylimits,rp.y), label=ezR:::.scatterplot2.rnp(df, !!vars[1], !!vars[2], !!(if (lines) zz), !!!(if (lost>0) list(lost=lost))), parse=TRUE))) +
            geom_smooth(aes(color=!!(if (lines) z)), method=lm, se=!!se, color=!!(if (!lines) line.color)) +
            !!(if (rug) expr(geom_rug(aes(color=!!z), sides='tr', position='jitter', linewidth=!!rug.size))) +
            !!(if (ellipse) expr(stat_ellipse(aes(color=!!z), type='norm'))) +
            !!(if (!is.null(z)) expr(scale_color_manual(values=!!colors))) +
            !!(if (!is.null(z)) expr(scale_shape_manual(values=!!shapes))) +
            labs(title=!!title, x=!!xlab, y=!!ylab, color=!!zlab, shape=!!zlab) +
            !!.plot.legend(legend.position, legend.box, legend.direction, legend.size) +
            !!(if (theme.apa) expr(theme_apa()))
    })
}

# r, n and p of y~x as a plotmath label. With z: r in each group and p of the interaction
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
