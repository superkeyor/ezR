# themes, fonts, colors, shapes

#' name of the font Times New Roman, which the plots of Rez use
#' @examples
#' RMN
#' @export
RMN = "Times New Roman"

# R finds a font for a pdf file, and on Windows for any plot, only if it is registered in each session.
# First the fonts that ez.setup imported: extrafont does not replace a font that is registered already.
.onLoad = function(libname, pkgname) {
    # a problem with the imported fonts must not keep Rez from loading
    try(suppressMessages(extrafont::loadfonts(quiet=TRUE)), silent=TRUE)
    # Times is part of R and of every pdf reader, and looks almost the same
    if (!RMN %in% names(pdfFonts())) do.call(pdfFonts, stats::setNames(list(pdfFonts()$Times), RMN))
    if (.Platform$OS.type=="windows" && !RMN %in% names(windowsFonts())) do.call(windowsFonts, stats::setNames(list(windowsFont(RMN)), RMN))
}

#' draw all point shapes with their numbers, for point.shape or pch
#' @seealso \code{\link{show.line}}, \code{\link{show.color}}
#' @export
show.shape = function(){
    # http://www.sthda.com/english/wiki/r-plot-pch-symbols-the-different-point-shapes-available-in-r
    print(ez.sprintf('
    Use the pch= option to specify symbols to use when plotting points.
    Specify border color (col=) and fill color (bg=, for symbols 21 through 25).
    ggplot2 default shapes (only 6): c(16,17,15,3,7,8)
    '))
    opar=par(font=2, mar=c(0.5,0,0,0))
    on.exit(par(opar))
    y=rev(c(rep(1,6),rep(2,5), rep(3,5), rep(4,5), rep(5,5)))
    x=c(rep(1:5,5),6)
    plot(x, y, pch = 0:25, cex=1.5, ylim=c(1,5.5), xlim=c(1,6.5),
       axes=FALSE, xlab="", ylab="", col='red', bg="green")
    text(x, y, labels=0:25, pos=3)
    par(mar=opar$mar,font=opar$font)
}

#' draw all line types with their numbers, for line.style or lty
#' @seealso \code{\link{show.shape}}, \code{\link{show.color}}
#' @export
show.line = function(){
    print(ez.sprintf('
    Use the lty= option to specify line types, lwd= width.
    '))
    # http://www.cookbook-r.com/Graphs/Shapes_and_line_types/
    opar = par(mar=c(0,0,0,0))
    on.exit(par(opar))
    # Set up the plotting area
    plot(NA, xlim=c(0,1), ylim=c(6.5, -0.5),
        xaxt="n", yaxt="n",
        xlab=NA, ylab=NA )
    # Draw the lines
    for (i in 0:6) {
        points(c(0.25,1), c(i,i), lty=i, lwd=2, type="l")
    }
    # Add labels
    text(0, 0, "0. 'blank'"   ,  adj=c(0,.5))
    text(0, 1, "1. 'solid'"   ,  adj=c(0,.5))
    text(0, 2, "2. 'dashed'"  ,  adj=c(0,.5))
    text(0, 3, "3. 'dotted'"  ,  adj=c(0,.5))
    text(0, 4, "4. 'dotdash'" ,  adj=c(0,.5))
    text(0, 5, "5. 'longdash'",  adj=c(0,.5))
    text(0, 6, "6. 'twodash'" ,  adj=c(0,.5))
}

#' draw colors with their codes, or tips on colors and all palettes of \code{\link{ez.palette}}
#' @param x a vector of colors. Leave it out for the tips and all palettes
#' @param name title to show in the middle (optional)
#' @param label whether to show the code of each color
#' @examples
#' show.color(ez.palette('Set1'), 'Set1')
#' show.color("#89DAF7")
#' @seealso \code{\link{ez.palette}}, \code{\link{show.shape}}, \code{\link{show.line}}
#' @export
show.color = function(x,name,label=TRUE){
    if (!missing(x)) {
        # codes modified from https://github.com/karthik/wesanderson/blob/master/R/colors.R
        n = length(x)
        opar = par(mar = c(0.5, 0.5, 0.5, 0.5))
        on.exit(par(opar))
        image(1:n, 1, as.matrix(1:n), col = x,
        xlab = "", ylab = "", xaxt = "n", yaxt = "n", bty = "n")
        rect(0, 0.9, n + 1, 1.1, col = rgb(1, 1, 1, 0.8), border = NA)
        if (label) text(1:n, 0.955, labels = x, cex = 1, family = "serif", col="dark grey")
        if (!missing(name)) text((n + 1) / 2, 1, labels = name, cex = 1, family = "serif")
        return(invisible(NULL))
    }

    print(ez.sprintf('
    Tips on color:
        # list all color names                      | # to see the color in a gg plot
            colors()                                |     ggplot_build(p)$data
        # rgb 2 hex                                 | # hex 2 rgb
            rgb(r,g,b,maxColorValue=255)            |     col2rgb("red"); col2rgb("#000d00")
        # Generates/Interpolates n colors           | # rgb to grey
            colorRampPalette(c("black","white"))(36)|     col2grey(col)

        # scale_color_manual (for points, lines, and outlines)
        # scale_fill_manual (for boxes, bars, and ribbons)
        scale_color_manual(values=cols,breaks=c("4","6","8"),labels=c("four","six","eight"))

        # RColorBrewer or visit http://colorbrewer2.org/
        RColorBrewer::display.brewer.all()
        # Y1OrRd...Blues (Sequential palettes): interval data
        # Set3...Accent (Qualitative palettes): nominal or categorical data
        # Spectral...BrBG (Diverging palettes):
        # Returns 8 colors from Set3 (which supports up to 12 colors)
        cols <- RColorBrewer::brewer.pal(8,"Set3")

        # Finally, ez.palette for my own color collections!
        # note the "n" scale_fill_gradientn
        p + scale_fill_gradientn(colors=ez.palette("matlab2",nn=100))
    '))

    print(ez.palette())
    return(invisible(NULL))
}

#' colors of a palette, or a picture of all palettes
#' @details Palettes: Default (used in the plots of Rez), Colorblind, Printer, matlab1, matlab2, ggplot2, those of RColorBrewer (Set1, Set2, Set3, Pastel1, Pastel2,
#' Paired, Dark2, Accent), and those of \href{https://wesandersonpalettes.tumblr.com/}{Wes Anderson Palettes} (Royal1, Zissou1, etc).
#' @param name name of the palette. Leave it out to draw all palettes with their names
#' @param n number of colors, all if left out. Most palettes have 4 to 12
#' @param type "discrete" takes the first n colors, "continuous" mixes new ones between them, for more colors than there are in the palette
#' @param nn number of colors for matlab1, matlab2 and ggplot2, which have any number of colors. Leave out n and type for these
#' @return a vector of colors. Without name, the names of the palettes
#' @examples
#' ez.palette("Set1", 3)
#' show.color(ez.palette("Cavalcanti1", 3))
#' ez.palette('ggplot2', nn=10)
#'
#' # more colors than there are in the palette
#' image(volcano, col=ez.palette("Zissou1", 21, type="continuous"))
#' image(volcano, col=ez.palette('matlab1', nn=100))
#'
#' # in a plot of Rez
#' ez.barplot(iris, "Sepal.Length~Species", colors=ez.palette("GrandBudapest1"))
#' # in a plot of ggplot2: + scale_color_manual(values=ez.palette("GrandBudapest1", 3))
#' @seealso \code{\link{show.color}}
#' @export
ez.palette = function(name, n, type = c("discrete", "continuous"), nn=10){
    # red, green and blue rise and fall along the colors: c(middle, width of the top, width of the base). The same colors as in the package colorRamps
    matlab = function(n, red, green, blue) {
        at = function(part) round((n-1)*part)+1
        ramp = function(middle, top, base) {
            from = max(1,at(middle-top/2)); to = min(n,at(middle+top/2)); y = numeric(n); y[from:to] = 1
            # a side of the ramp, which may start before the first or end after the last color
            side = function(start, end, values) {i = start:end; seen = i>=1 & i<=n; y[i[seen]] <<- seq(values[1],values[2],length.out=length(i))[seen]}
            side(at(middle-base/2), from, 0:1); side(to, at(middle+base/2), 1:0)
            y
        }
        rgb(do.call(ramp,as.list(red)), do.call(ramp,as.list(green)), do.call(ramp,as.list(blue)))
    }
    # codes modified from https://github.com/karthik/wesanderson/blob/master/R/colors.R
    palettes = list(
        BottleRocket1 = c("#A42820", "#5F5647", "#9B110E", "#3F5151", "#4E2A1E", "#550307", "#0C1707"),
        BottleRocket2 = c("#FAD510", "#CB2314", "#273046", "#354823", "#1E1E1E"),
        Rushmore1 = c("#E1BD6D", "#EABE94", "#0B775E", "#35274A" ,"#F2300F"),
        Royal1 = c("#899DA4", "#C93312", "#FAEFD1", "#DC863B"),
        Royal2 = c("#9A8822", "#F5CDB4", "#F8AFA8", "#FDDDA0", "#74A089"),
        Zissou1 = c("#3B9AB2", "#78B7C5", "#EBCC2A", "#E1AF00", "#F21A00"),
        Darjeeling1 = c("#FF0000", "#00A08A", "#F2AD00", "#F98400", "#5BBCD6"),
        Darjeeling2 = c("#ECCBAE", "#046C9A", "#D69C4E", "#ABDDDE", "#000000"),
        Chevalier1 = c("#446455", "#FDD262", "#D3DDDC", "#C7B19C"),
        FantasticFox1 = c("#DD8D29", "#E2D200", "#46ACC8", "#E58601", "#B40F20"),
        Moonrise1 = c("#F3DF6C", "#CEAB07", "#D5D5D3", "#24281A"),
        Moonrise2 = c("#798E87", "#C27D38", "#CCC591", "#29211F"),
        Moonrise3 = c("#85D4E3", "#F4B5BD", "#9C964A", "#CDC08C", "#FAD77B"),
        Cavalcanti1 = c("#D8B70A", "#02401B", "#A2A475", "#81A88D", "#972D15"),
        GrandBudapest1 = c("#F1BB7B", "#FD6467", "#5B1A18", "#D67236"),
        GrandBudapest2 = c("#E6A0C4", "#C6CDF7", "#D8A499", "#7294D4"),
        IsleofDogs1 = c("#9986A5", "#79402E", "#CCBA72", "#0F0D0E", "#D9D0D3", "#8D8680"),
        IsleofDogs2 = c("#EAD3BF", "#AA9486", "#B6854D", "#39312F", "#1C1718"),
        matlab1 = matlab(nn, c(.75,.25,1), c(.5,.25,1), c(.25,.25,1)),
        matlab2 = matlab(nn, c(.8,.2,1), c(.5,.4,.8), c(.2,.2,1)),
        # default ggplot color
        ggplot2 = hcl(h=seq(15,375,length=nn+1),l=65,c=100)[1:nn],
        # from RColorBrewer
        # f <- function(pal) RColorBrewer::brewer.pal(RColorBrewer::brewer.pal.info[pal, "maxcolors"], pal)
        # f("Set1")
        Set3 = c('#8DD3C7', '#FFFFB3', '#BEBADA', '#FB8072', '#80B1D3', '#FDB462', '#B3DE69', '#FCCDE5', '#D9D9D9', '#BC80BD', '#CCEBC5', '#FFED6F'),
        Set2 = c('#66C2A5', '#FC8D62', '#8DA0CB', '#E78AC3', '#A6D854', '#FFD92F', '#E5C494', '#B3B3B3'),
        Set1 = c('#E41A1C', '#377EB8', '#4DAF4A', '#984EA3', '#FF7F00', '#FFFF33', '#A65628', '#F781BF', '#999999'),
        Pastel2 = c('#B3E2CD', '#FDCDAC', '#CBD5E8', '#F4CAE4', '#E6F5C9', '#FFF2AE', '#F1E2CC', '#CCCCCC'),
        Pastel1 = c('#FBB4AE', '#B3CDE3', '#CCEBC5', '#DECBE4', '#FED9A6', '#FFFFCC', '#E5D8BD', '#FDDAEC', '#F2F2F2'),
        Paired = c('#A6CEE3', '#1F78B4', '#B2DF8A', '#33A02C', '#FB9A99', '#E31A1C', '#FDBF6F', '#FF7F00', '#CAB2D6', '#6A3D9A', '#FFFF99', '#B15928'),
        Dark2 = c('#1B9E77', '#D95F02', '#7570B3', '#E7298A', '#66A61E', '#E6AB02', '#A6761D', '#666666'),
        Accent = c('#7FC97F', '#BEAED4', '#FDC086', '#FFFF99', '#386CB0', '#F0027F', '#BF5B17', '#666666'),
        Set1Remix = c("#984EA3","#377EB8","#4DAF4A","#FF7F00","#E41A1C","#FFFF33","#A65628","#F781BF"),
        # Jerry remixed from Set 3
        Default = c("#B3DE69","#80B1D3","#BC80BD","#FB8072","#FDB462",'#FFED6F', '#CCEBC5', '#D9D9D9', '#FCCDE5', '#BEBADA', '#FFFFB3', '#8DD3C7'),
        # well, I tested with col2grey(), not so true. Not sure about actual bw printer
        Printer = c("#FDAE61","#2B83BA","#D7191C","#ABDDA4","#FFFFBF"),
        Colorblind = c("#E69F00", "#56B4E9", "#009E73", "#F0E442", "#0072B2", "#D55E00","#CC79A7","#000000")
    )
    if (missing(name)){
        palnames = names(palettes); palcolors = palettes
        # codes borrowed from ColorBrewer
        # nr row, nc col
        nr = length(palcolors); n = sapply(palcolors,length); nc = max(n)
        opar = par(mgp=c(2,0.25,0))
        on.exit(par(opar))
        plot(1, 1, xlim=c(0,(nc+1)), ylim=c(0,nr), type="n", axes=FALSE, bty="n", xlab="",ylab="")
        for (i in 1:nr){
        nj = n[i]
        color = palcolors[[i]]
        rect(xleft=1:nj, ybottom=i-1, xright=2:(nj+1), ytop=i-0.2, col=color, border="light grey")
        }
        # (x,nr); (1:nr)-y, where y between ybottom and ytop
        text(rep(0.8,nr),(1:nr)-0.6, labels=palnames, xpd=TRUE, adj=1)
        return(palnames)
    }

    # use first one
    type = match.arg(type)

    pal = palettes[[name]]
    if (is.null(pal))
    stop("Palette not found.")

    if (missing(n)) {
    n = length(pal)
    }

    if (type == "discrete" && n > length(pal)) {
    stop("Number of requested colors greater than what palette can offer")
    }

    out = switch(type,
    continuous = grDevices::colorRampPalette(pal)(n),
    discrete = pal[1:n]
    )
    out
    # structure(out, class = "palette", name = name)
}

#' find the color that looks like fore, if it is drawn transparent over another color
#' @param fore the color to look like, as c(r,g,b) with 0-255, a name or #hex
#' @param opacity 0-1, how opaque the new color is drawn
#' @param back the color behind it, as c(r,g,b), a name or #hex, white by default
#' @return a color. Not exact if no such color exists, eg, for a dark fore on white with a low opacity
#' @examples
#' color.reverse('#89DAF7')    # "#13B5EF" with opacity 0.5 on white looks like #89DAF7
#' @export
color.reverse = function(fore,opacity=0.5,back=c(255,255,255)){
    # https://graphicdesign.stackexchange.com/a/113050/172669
    if (length(fore)==1) {fore=col2rgb(fore)}
    if (length(back)==1) {back=col2rgb(back)}
    res = c()
    for (i in 1:3) {
        res[i] = (fore[i] - (1-opacity)*back[i])/opacity
        if (res[i]<0) {res[i]=res[i]+255}
    }
    return(rgb(res[1],res[2],res[3],maxColorValue=255))
}

#' convert colors to grey, to see how a plot looks when it is printed in black and white
#' @param color a vector of colors: names, #hex, or numbers in palette()
#' @return a vector of greys
#' @note grey = 0.3*red + 0.59*green + 0.11*blue
#' @examples
#' col2grey(c('red','green','blue'))
#' par(mfcol=c(1,2))
#' barplot(1:3, col=c('red','green','blue'))
#' barplot(1:3, col=col2grey(c('red','green','blue')))
#' par(mfcol=c(1,1))
#' @export
col2grey = function(color){
    # https://github.com/cran/DescTools/blob/master/R/DescTools.r
    rgb = col2rgb(color)
    g = rbind( c(0.3, 0.59, 0.11) ) %*% rgb
    rgb(g, g, g, maxColorValue=255)
}

#' @rdname col2grey
#' @export
col2gray = col2grey

#' open help for ggplot2 in the browser: the reference, or the Cookbook for R
#' @description gghelp opens the \href{https://ggplot2.tidyverse.org/reference/}{reference of ggplot2},
#' ggcook the pages on plots of the \href{http://www.cookbook-r.com/Graphs/}{Cookbook for R}.
#' @param fun name of a ggplot2 function, in quotes. Leave it out for the list of all
#' @examples
#' \dontrun{
#' gghelp()
#' gghelp("theme")
#' ggcook()
#' }
#' @author Jerry, after gghelp and ggcook of \href{https://github.com/trinker/plotflow}{trinker/plotflow}
#' @export
gghelp = function(fun) {
    if(missing(fun)) fun = "" else fun = paste0(fun, ".html")
    browseURL(sprintf("https://ggplot2.tidyverse.org/reference/%s", fun))
}

#' @rdname gghelp
#' @export
ggcook = function() {
    ## browseURL("http://www.cookbook-r.com/Graphs/#graphs-with-ggplot2")
    browseURL("http://www.cookbook-r.com/Graphs/")
}

# all apa themes: no background nor grid, everything drawn in one color (ink). size NULL=inherit
.theme_ink = function(ink, plot.box, title.size=NULL, lab.size=NULL, text.size=NULL, lab.face='bold') {
    txt = function(size=NULL, ...) element_text(family=RMN, size=size, colour=ink, ...)
    theme(
        plot.title = txt(title.size, face='bold'),
        legend.title = txt(),
        legend.text = txt(),
        strip.text.x = txt(text.size),
        strip.text.y = txt(text.size),
        axis.title.x = txt(lab.size, face=lab.face),
        axis.title.y = txt(lab.size, face=lab.face, angle=90),
        axis.text.x = txt(text.size),
        axis.text.y = txt(text.size),
        axis.ticks = element_line(colour=ink),
        axis.line = if (!plot.box) element_line(colour=ink),
        panel.background = element_rect(fill=NA, colour=NA),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.border = element_rect(fill=NA, colour=if (plot.box) ink else NA)
    )
}

.theme_blackapa = function(plot.box, ...) {
    ez.pprint("geom_point/line/errorbar/bar color cannot be changed with theme; modify original codes: color='grey55'")
    .theme_ink('grey55', plot.box, ...) + theme(
        legend.background = element_rect(color=NA, fill='black'),
        legend.key = element_rect(color=NA, fill='black'),
        legend.box.background = element_rect(colour='grey55'),
        strip.background = element_rect(fill='grey30', color='grey10'),
        plot.background = element_rect(color='black', fill='black')
    )
}

#' APA style for ggplot2: no background or grid, Times New Roman, and larger text
#' @details The plots of Rez have it by default (theme.apa=TRUE). The size of the legend does not change.
#' @param plot.box TRUE draws a box around the plot, FALSE only the x and y axis
#' @param title.size font size of the title
#' @param lab.size font size of the axis titles
#' @param text.size font size of the axis texts
#' @note Before the fonts of the computer are imported (\code{\link[extrafont]{font_import}}), a pdf file has Times, which looks almost the same
#' @examples
#' library(ggplot2)
#' p = ggplot(mtcars, aes(factor(cyl))) + geom_bar()
#' p + theme_apa()
#' @seealso \code{\link{theme_apa_nosize}}, \code{\link{theme_blackapa}}, \code{\link[ggplot2]{theme}}
#' @author Jerry, after theme_apa of \href{https://github.com/trinker/plotflow}{trinker/plotflow}
#' @export
theme_apa = function(plot.box = FALSE, title.size = 20, lab.size = 18, text.size = 16){
    .theme_ink('black', plot.box, title.size, lab.size, text.size)
}

#' APA style for ggplot2 as \code{\link{theme_apa}}, but without a change of the font sizes
#' @param plot.box TRUE draws a box around the plot, FALSE only the x and y axis
#' @note Before the fonts of the computer are imported (\code{\link[extrafont]{font_import}}), a pdf file has Times, which looks almost the same
#' @examples
#' library(ggplot2)
#' p = ggplot(mtcars, aes(factor(cyl))) + geom_bar()
#' p + theme_apa_nosize()
#' @seealso \code{\link{theme_apa}}, \code{\link[ggplot2]{theme}}
#' @author Jerry, after theme_apa of \href{https://github.com/trinker/plotflow}{trinker/plotflow}
#' @export
theme_apa_nosize = function(plot.box = FALSE){
    .theme_ink('black', plot.box, lab.face=NULL)
}

#' black style for ggplot2, eg, for slides: as \code{\link{theme_apa}}, but grey on black
#' @details A theme cannot change the color of points, lines and bars. Give them a light color, eg, color='grey55'.
#' @param plot.box TRUE draws a box around the plot, FALSE only the x and y axis
#' @param lab.size font size of the axis titles. The title of the plot is 2 larger
#' @param text.size font size of the axis texts
#' @examples
#' library(ggplot2)
#' ggplot(mtcars, aes(factor(cyl))) + geom_bar(fill="white") + theme_blackapa()
#' ggplot(mtcars, aes(wt, mpg)) + geom_point(color="lightblue") + theme_blackapa()
#' @seealso \code{\link{theme_blackapa_nosize}}, \code{\link{theme_apa}}, \code{\link[ggplot2]{theme}}
#' @references \url{https://jonlefcheck.net/2013/03/11/black-theme-for-ggplot2-2/} \url{https://gist.github.com/jslefche/eff85ef06b4705e6efbc}
#' @author Jerry, after theme_black of Jon Lefcheck (\url{https://jonlefcheck.net/})
#' @export
theme_blackapa = function(plot.box = TRUE, lab.size = 18, text.size = 16) {
    .theme_blackapa(plot.box, lab.size+2, lab.size, text.size)
}

#' black style for ggplot2 as \code{\link{theme_blackapa}}, but without a change of the font sizes
#' @param plot.box TRUE draws a box around the plot, FALSE only the x and y axis
#' @examples
#' library(ggplot2)
#' ggplot(mtcars, aes(factor(cyl))) + geom_bar(fill="white") + theme_blackapa_nosize()
#' @seealso \code{\link{theme_blackapa}}, \code{\link[ggplot2]{theme}}
#' @references \url{https://jonlefcheck.net/2013/03/11/black-theme-for-ggplot2-2/} \url{https://gist.github.com/jslefche/eff85ef06b4705e6efbc}
#' @author Jerry, after theme_black of Jon Lefcheck (\url{https://jonlefcheck.net/})
#' @export
theme_blackapa_nosize = function(plot.box = TRUE) {
    .theme_blackapa(plot.box)
}
