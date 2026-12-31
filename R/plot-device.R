# several plots on a page, pdf

#' @rdname multiplot
#' @export
ggmultiplot = function(...) multiplot(...)

#' several plots in one figure
#' @description For plots of ggplot2 and lattice, so for all plots that Rez functions return, but not for plots of plot() (see \code{\link{ez.subplot}}).
#' ggmultiplot is the same function.
#' @param ... the plots, or for ggmultiplot also any of the arguments below
#' @param plotlist the plots as a list, instead of or in addition to those in ...
#' @param cols number of columns. NULL=automatic. Ignored if there is a layout
#' @param layout a matrix that says where each plot goes, eg, matrix(c(1,2,3,3), nrow=2, byrow=TRUE):
#' \cr plot 1 in the upper left, 2 in the upper right, and 3 all the way across the bottom. NA stays empty
#' @param title title of the figure. NULL or '' for none
#' @param title.size font size of the title
#' @return nothing (NULL)
#' @examples
#' \dontrun{
#' p1 = ez.barplot(iris, "Sepal.Length~Species")
#' p2 = ez.hist(iris, "Sepal.Length|Species")
#' p3 = ez.scatterplot(iris, "Sepal.Length~Petal.Length")
#' multiplot(p1, p2, p3, cols=3)
#' multiplot(plotlist=list(p1,p2,p3), layout=matrix(c(1,2,3,3), nrow=2, byrow=TRUE), title='Iris')
#' }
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

#' save the plot on the screen as a pdf file, wrapper of \code{\link{dev.copy2pdf}}
#' @details The fonts are embedded in the file if Ghostscript is installed, so that it looks the same on other computers.
#' @param path name of the pdf file
#' @param width width in inches. The default is US letter in landscape. A4 is 11.7 x 8.3
#' @param height height in inches
#' @param ... passed to \code{\link{dev.copy2pdf}}
#' @examples
#' \dontrun{
#' ez.barplot(iris, "Sepal.Length~Species")
#' ez.export("barplot.pdf", width=7, height=5)
#' }
#' @seealso \code{\link{ez.pdfon}} to save without showing the plot, \code{\link[extrafont]{embed_fonts}}
#' @export
ez.export = function(path="RPlot.pdf", width = 11, height = 8.5, ...) {
    # in the version for CRAN, path has no default, and dev.copy2pdf would then save as Rplot.pdf
    force(path)
    dev.copy2pdf(file=path, width = width, height = height, ...)
    # embedding needs Ghostscript. The file is fine without, on computers that have the fonts
    embedded = tryCatch({extrafont::embed_fonts(path); TRUE}, error=function(e) FALSE, warning=function(w) FALSE)
    # If outfile is not specified, it will overwrite the original file
    cat(if (embedded) 'Image exported. Font embedded.\n' else 'Image exported. Fonts not embedded, install Ghostscript for that.\n')
}

#' draw all following plots into a pdf file, until \code{\link{ez.pdfoff}}, same as \code{\link{pdf}}
#' @param ... passed to \code{\link{pdf}}: name of the file, width and height in inches (US letter is 8.5 x 11, A4 8.3 x 11.7), onefile=TRUE for all plots in one file
#' @note within a function, a loop or a script that is sourced, use print() around each plot
#' @examples
#' \dontrun{
#' ez.pdfon("plots.pdf", width=10, height=10, onefile=TRUE)
#' print(ez.barplot(iris, "Sepal.Length~Species"))
#' print(ez.barplot(iris, "Sepal.Width~Species"))
#' ez.pdfoff()
#' }
#' @seealso \code{\link{ez.pdfoff}}, \code{\link{ez.export}}, \code{\link[extrafont]{embed_fonts}} to embed the fonts afterwards
#' @export
ez.pdfon = function(...) pdf(...)

#' finish the pdf file that was started with \code{\link{ez.pdfon}}, same as \code{\link{dev.off}}
#' @param ... passed to \code{\link{dev.off}}
#' @seealso \code{\link{ez.pdfon}}, \code{\link{ez.export}}
#' @export
ez.pdfoff = function(...) dev.off(...)

#' divide the figure into n rows and m columns, for the next plots of plot(), like subplot in matlab, wrapper of \code{\link{par}}
#' @details Call ez.subplot(1,1) or dev.off() to go back to one plot. For plots of ggplot2 and lattice, see \code{\link{multiplot}}.
#' @param n number of rows
#' @param m number of columns
#' @param arr order in which the plots are drawn: 'row' (row by row) or 'col' (column by column)
#' @param xpd where drawing is cut off: NA=at the edge of the whole figure, TRUE=at the edge of each plot with its margins, FALSE=at the axes
#' @param ... passed to \code{\link{par}}
#' @examples
#' ez.subplot(1, 2)
#' plot(1:10)
#' hist(mtcars$mpg)
#' ez.subplot(1, 1)
#' @export
ez.subplot = function(n=1, m=1, arr='row', xpd=NA, ...){
    if(arr=='row'){
        par(mfrow=c(n,m), xpd=xpd, ...)
    } else {
        par(mfcol=c(n,m), xpd=xpd, ...)
    }
}

#' draw a small plot inside an existing one, at a position given in the units of its axes
#' @param fun the code that draws the small plot, eg, plot(1:10). Several lines go into braces
#' @param x the position on the x axis, or two values: the left and right end of the small plot.
#' Or a keyword like "topright". If it is missing, click on two corners
#' @param y the position on the y axis, or two values: the bottom and top of the small plot
#' @param size width and height of the small plot in inches, if x and y are a position
#' @param vadj which part of the small plot is at y: 0=its bottom, 0.5=its middle, 1=its top
#' @param hadj which part of the small plot is at x: 0=its left, 0.5=its middle, 1=its right
#' @param inset distance from the border as a fraction of the plot, if x is a keyword like "topright"
#' @param type 'plt'=x, y are for the area within the axes of the small plot, 'fig'=for all of it with its margins
#' @param pars a list of parameters for \code{\link{par}}, applied before drawing
#' @examples
#' plot(1:10, 1:10, main="Plot 1")
#' ez.embed(plot(10,10, xlab="", ylab=""), x=2, y=8, size=c(0.5, 0.5))
#' ez.embed(hist(mtcars$mpg, main="", xlab="", ylab=""), "bottomright", size=c(1, 1))
#' @references from subplot of the package TeachingDemos, http://cran.r-project.org/web/packages/TeachingDemos/TeachingDemos.pdf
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
