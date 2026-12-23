# several plots on a page, pdf

#' multiple plot function, accepts a list of ggplot (not plot) objects
#' @param ... ggplot objects, and the arguments of \code{\link{multiplot}}: plotlist, cols, layout, title, title.size
#' @return nothing (NULL)
#' @examples
#' plots <- list()  # new empty list
#' for (i in 1:6) {
#'     p1 = qplot(1:10, rnorm(10), main = i)
#'     plots[[i]] <- p1  # add each plot into plot list
#' }
#' ggmultiplot(plotlist = plots, cols = 3)
#'
#' ggmultiplot(p1,p2,p3, cols = 3)
#'
#' plots <- list()
#' for (i in 1:5) {
#'     p1 = qplot(1:10, rnorm(10), main = i)
#'     plots[[i]] <- p1
#' }
#' layout <- matrix(c(1, 1, 2, 3, 4, 5), nrow = 2, byrow = TRUE)
#' ggmultiplot(plotlist = plots, layout = layout)
#' layout <- matrix(c(1, NA, 2,
#'                    3, 4, 5), nrow = 2, byrow = TRUE)  # NA for placeholder
#' ggmultiplot(plotlist = plots, layout = layout)
#' @references \href{http://www.cookbook-r.com/Graphs/Multiple_graphs_on_one_page_(ggplot2)/}{Cookbook R}
#' @export
ggmultiplot = function(...) multiplot(...)

#' multiple plot function, accepts a list of lattice plot (not ggplot) objects
#' @param ... the lattice plots
#' @param plotlist objects can be passed in ..., or to plotlist (as a list of plot objects)
#' (p1,p2,p3), (plotlist=list(p1,p2,p3)), or (p1,plotlist=list(p2,p3))
#' @param cols   Number of columns in layout. If present, 'cols' is ignored. If both cols and layout NULL, auto calculate
#' @param layout A matrix specifying the layout.
#' \cr If the layout is something like matrix(c(1,2,3,3), nrow=2, byrow=TRUE),
#' \cr then plot 1 will go in the upper left, 2 will go in the upper right, and
#' \cr 3 will go all the way across the bottom.
#' @param title string, NULL or '' both fine
#' @param title.size font size of the title
#' @return nothing (NULL)
#' @examples
#' # examples for ggmultiplot, as reference here
#' plots <- list()  # new empty list
#' for (i in 1:6) {
#'     p1 = qplot(1:10, rnorm(10), main = i)
#'     plots[[i]] <- p1  # add each plot into plot list
#' }
#' ggmultiplot(plotlist = plots, cols = 3)
#'
#' ggmultiplot(p1,p2,p3, cols = 3)
#'
#' plots <- list()
#' for (i in 1:5) {
#'     p1 = qplot(1:10, rnorm(10), main = i)
#'     plots[[i]] <- p1
#' }
#' layout <- matrix(c(1, 1, 2, 3, 4, 5), nrow = 2, byrow = TRUE)
#' ggmultiplot(plotlist = plots, layout = layout)
#' layout <- matrix(c(1, NA, 2,
#'                    3, 4, 5), nrow = 2, byrow = TRUE)  # NA for placeholder
#' ggmultiplot(plotlist = plots, layout = layout)
#' @references inspired by \href{http://www.cookbook-r.com/Graphs/Multiple_graphs_on_one_page_(ggplot2)/}{Cookbook R}
#' @export
multiplot = function(..., plotlist=NULL, cols=NULL, layout=NULL, title='', title.size=20) {
    # Make a list from the ... arguments and plotlist
    # remove NULL objects from ..., see https://stackoverflow.com/a/48519190/2292993
    plots = c(Filter(Negate(is.null), list(...)), plotlist)


    numPlots = length(plots)
    if (is.null(cols)) {cols=floor(sqrt(length(plots)))}

    # If layout is NULL, then use 'cols' to determine layout
    if (is.null(layout)) {
        # Make the panel
        # ncol: Number of columns of plots
        # nrow: Number of rows needed, calculated from # of cols
        layout = matrix(seq(1, cols * ceiling(numPlots/cols)),
                         ncol = cols, nrow = ceiling(numPlots/cols))
    }

    if (numPlots==1) {
        print(plots[[1]])

    } else {
        gridExtra::grid.arrange(grobs=plots,layout_matrix=layout,
            top=grid::textGrob(title,gp=grid::gpar(fontsize=title.size,fontface=2,fontfamily=RMN)))

        # # other example usage for reference:
        # gridExtra::grid.arrange(p1,p2,p3,layout_matrix=matrix(c(NA,1,2,3,4,5), nrow=2, byrow=TRUE) )
        # gridExtra::grid.arrange(p1,p2,p3,ncol=2)
        # gridExtra::grid.arrange(p1,p2,p3,nrow=2)
        # plist <- list(p1,p2,p3)
        # gridExtra::grid.arrange(grobs=plist,ncol=floor(sqrt(length(plist))))
    }
}

#' wrapper of \code{\link{dev.copy2pdf}}
#' @param file name of the pdf file
#' @param width width in inches
#' @param height height in inches
#' @param ... passed to \code{\link{dev.copy2pdf}}
#' @note internally also use \code{\link[extrafont]{embed_fonts}} to embed fonts
#' @examples
#' # A4:     width 7(inches) height = 5
#' # Letter: 8.5 x 11 (portrait default ie, 11 x 8.5)
#' @seealso \code{\link{pdf}} \code{\link{ez.pdfon}} \code{\link{ez.pdfoff}}
#' @export
ez.export = function(file = "RPlot.pdf", width = 11, height = 8.5, ...) {
    dev.copy2pdf(file=file, width = width, height = height, ...)
    # embedding needs Ghostscript. The file is fine without, on computers that have the fonts
    embedded = tryCatch({extrafont::embed_fonts(file); TRUE}, error=function(e) FALSE, warning=function(w) FALSE)
    # If outfile is not specified, it will overwrite the original file
    cat(if (embedded) 'Image exported. Font embedded.\n' else 'Image exported. Fonts not embedded, install Ghostscript for that.\n')
}

#' wrapper of \code{\link{pdf}}, direct all plotting to a pdf file(s)
#' @param ... passed to \code{\link{pdf}}
#' @note additionally one can use \code{\link[extrafont]{embed_fonts}} to embed fonts after dev.off()
#' @examples
#' # A4:     width 7(inches) height = 5
#' # Letter: 8.5 x 11
#' ez.pdfon("Living_All.pdf",width=10,height=10,onefile=T)
#' ez.plot(jd.result,"ageout_rural|group")
#' ez.plot(jd.result,"n_rural|group")
#' ez.pdfoff()
#' @seealso \code{\link{ez.export}} \code{\link{ez.pdfoff}}
#' @export
ez.pdfon = function(...) pdf(...)

#' wrapper of \code{\link{dev.off}}
#' @param ... passed to \code{\link{dev.off}}
#' @note additionally one can use \code{\link[extrafont]{embed_fonts}} to embed fonts after dev.off()
#' @examples
#' # A4:     width 7(inches) height = 5
#' # Letter: 8.5 x 11
#' @seealso \code{\link{ez.export}} \code{\link{ez.pdfon}}
#' @export
ez.pdfoff = function(...) dev.off(...)

#' subplot, wrapper of \code{\link{par}}
#' @param n number of rows
#' @param m number of columns
#' @param arr arrangement, 'col' (draw colwise) or 'row' (drow rowise)
#' @param xpd Clipping can occur either to the whole device (xpd = NA), to the current figure region (xpd = TRUE), or to the current plot region (xpd = FALSE, the default).
#' @param ... passed to \code{\link{par}}
#' @examples
#' # subplot(n,m,...) divides the current figure into an n-by-m grid
#' # A vector of the form c(n, m). Subsequent figures will be drawn in an n-by-m array on the device
#' # by columns (mfcol), or rows (mfrow), respectively.
#' # see more ?par
#' # call ez.subplot() again ie, ez.subplot(1,1), or call dev.off() to reset
#' @export
ez.subplot = function(n=1, m=1, arr='row', xpd=NA, ...){
    if(arr=='row'){
        par(mfrow=c(n,m), xpd=xpd, ...)
    } else {
        par(mfcol=c(n,m), xpd=xpd, ...)
    }
}

#' embed a new plot within an existing plot at the coordinates specified (in user units of the existing plot)
#' @param fun the code that draws the plot, or a function
#' @param x x coordinates of the new plot: the position, or its left and right
#' @param y y coordinates of the new plot: the position, or its bottom and top
#' @param size width and height of the new plot in inches, if x and y are a position
#' @param vadj vertical position of the plot relative to y, 0-1
#' @param hadj horizontal position of the plot relative to x, 0-1
#' @param inset distance from the border as a fraction of the plot, if x is a keyword like "topright"
#' @param type 'plt'=x, y are for the plot region, 'fig'=for the whole figure with its margins
#' @param pars a list of parameters for \code{\link{par}}, applied before drawing
#' @examples
#' # see from http://cran.r-project.org/web/packages/TeachingDemos/TeachingDemos.pdf
#' # e.g.,
#' # 3 rows subplots
#' par(mfrow=c(3,1) )
#'
#' plot(1:10, 1:10, main = "Plot 1")
#' # draw another arbitrary subplot
#' ez.embed(plot(10,10, xlab="", ylab=""), x=2, y=8, size = c(0.5, 0.5) )
#'
#' # demonstrates mfg usage, draw the third plot before the drawing the second
#' par(mfg=c(3,1) ); plot(11:20, 11:20, main = "Plot 3")
#' ez.embed(plot(10,10, xlab="", ylab=""), x=12, y=18, size = c(0.5, 0.5))
#'
#' par(mfg=c(2,1)); plot(21:30, 21:30, main = "Plot 2")
#' ez.embed(plot(10,10, xlab="", ylab=""), x=22, y=28, size = c(0.5, 0.5))
#' @export
ez.embed = function(fun, x, y=NULL, size=c(1,1), vadj=0.5, hadj=0.5,
                   inset=c(0,0), type=c('plt','fig'), pars=NULL){
    type = match.arg(type)
    old.par = par( c(type, 'usr', names(pars) ) )
    on.exit(par(old.par))
    if(missing(x)) x = locator(2)
    if(is.character(x)) {
        if(length(inset) == 1) inset = rep(inset,2)
        x.char = x
        tmp = par('usr')
        x = (tmp[1]+tmp[2])/2
        y = (tmp[3]+tmp[4])/2
        if( length(grep('left',x.char, ignore.case=TRUE))) {
            x = tmp[1] + inset[1]*(tmp[2]-tmp[1])
            if(missing(hadj)) hadj = 0
        }
        if( length(grep('right',x.char, ignore.case=TRUE))) {
            x = tmp[2] - inset[1]*(tmp[2]-tmp[1])
            if(missing(hadj)) hadj = 1
        }
        if( length(grep('top',x.char, ignore.case=TRUE))) {
            y = tmp[4] - inset[2]*(tmp[4]-tmp[3])
            if(missing(vadj)) vadj = 1
        }
        if( length(grep('bottom',x.char, ignore.case=TRUE))) {
            y = tmp[3] + inset[2]*(tmp[4]-tmp[3])
            if(missing(vadj)) vadj = 0
        }
    }
    xy = xy.coords(x,y)
    if(length(xy$x) != 2){
        pin = par('pin')
        tmpx = grconvertX( xy$x[1], to='npc' )
        tmpy = grconvertY( xy$y[1], to='npc' )
        x = c( tmpx - hadj*size[1]/pin[1],
                tmpx + (1-hadj)*size[1]/pin[1] )
        y = c( tmpy - vadj*size[2]/pin[2],
                tmpy + (1-vadj)*size[2]/pin[2] )
        xyx = grconvertX(x, from='npc', to='nfc')
        xyy = grconvertY(y, from='npc', to='nfc')
    } else {
        xyx = grconvertX(x, to='nfc')
        xyy = grconvertY(y, to='nfc')
    }

    par(pars)
    if(type=='fig'){
        par(fig=c(xyx,xyy), new=TRUE)
    } else {
        par(plt=c(xyx,xyy), new=TRUE)
    }
    fun
    tmp.par = par(no.readonly=TRUE)

    return(invisible(tmp.par))
}
