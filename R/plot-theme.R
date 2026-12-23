# themes, fonts, colors, shapes

#' creat shorthand for Times New Roman cross-platform
#' @export
# from https://github.com/trinker/plotflow/
RMN = ifelse(Sys.info()["sysname"]=="Windows", windowsFont("Times New Roman"), "Times New Roman")

#' show shape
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

#' show line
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

#' show color
#' @param x color vector to show, if not provided, show all colors in ez.palette
#' @param name display name for the color v (optional)
#' @param label T/F display actual color code for each v
#' @examples
#' # show.color(ez.palette('Zhu'),'Current') show.color("#89DAF7")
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
        p + scale_fill_gradientn(colors=ez.palette("matlabcolor2",nn=100))
    '))

    print(ez.palette())
    return(invisible(NULL))
}

#' palette generator
#' @param name Name of desired palette. To see all colors, call ez.palette() with no parameter.
#' @param n Number of colors desired. Unfortunately most palettes now only
#'   have 4 or 5 colors. But hopefully we'll add more palettes soon. All color
#'   schemes are derived from the most excellent Tumblr blog:
#'   \href{http://wesandersonpalettes.tumblr.com/}{Wes Anderson Palettes}.
#'   If omitted, uses all colors
#' @param type Either "continuous" or "discrete". Use continuous if you want
#'   to automatically interpolate between colors
#' @param nn For a few palettes that natively support color interpolatation. See example below.
#' @return A vector of colors. To see the colors, call show.color()
#' @examples
#' ez.palette("Royal1")
#' ez.palette("GrandBudapest1")
#' ez.palette("Cavalcanti1")
#' ez.palette("Cavalcanti1", 3)
#' show.color(ez.palette("Cavalcanti1", 3))
#'
#' # If you need more colours than normally found in a palette, you
#' # can use a continuous palette to interpolate between existing
#' # colours
#' pal <- ez.palette(name = "Zissou1", 21, type = "continuous")
#' image(volcano, col = pal)
#'
#' ez.palette('matlabcolor',nn=100)  # do not specify n and type
#' ez.palette('matlabcolor2',nn=100)
#' ez.palette('ggcolor',nn=10)
#' rep(ez.palette('ggcolor',nn=10),2)
#'
#' # in action
#' qplot(Sepal.Length,
#'       Petal.Length,
#'       data = iris,
#'       color = Species,
#'       size = Petal.Width)+
#' theme_bw()+
#' scale_color_manual(values = ez.palette("GrandBudapest1",3))
#' @export
ez.palette = function(name, n, type = c("discrete", "continuous"), nn=10){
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
        matlab1 = colorRamps::matlab.like(nn),
        matlab2 = colorRamps::matlab.like2(nn),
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
        Zhu = c("#B3DE69","#80B1D3","#BC80BD","#FB8072","#FDB462",'#FFED6F', '#CCEBC5', '#D9D9D9', '#FCCDE5', '#BEBADA', '#FFFFB3', '#8DD3C7'),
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

#' calculate reverse color given an opacity
#' @param fore top layer color in c(r,g,b) or #hex
#' @param opacity 0...1
#' @param back bottom layer color in c(r,g,b) or #hex default white background
#' @return A vector of colors. To see the colors, call show.color()
#' @examples
#' # ('#89DAF7')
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

#' convert colors to grey/grayscale so that you can see how your plot will look after photocopying or printing to a non-color printer
#' @param color vector of any of the three kind of R colors, i.e., either a color name (an element of colors()), a hexadecimal string of the form "#rrggbb" or "#rrggbbaa" (see rgb), or an integer i meaning palette()[i]. Non-string values are coerced to integer.
#' @return A vector of colors (greys) corresponding to the input colors.
#' @note Converts colors to greyscale using the formula grey = 0.3*red + 0.59*green + 0.11*blue. This allows you to see how your color plot will approximately look when printed on a non-color printer or photocopied.
#' @examples
#' par(mfcol=c(2,2))
#' tmp <- 1:3
#' names(tmp) <- c('red','green','blue')
#'
#' barplot(tmp, col=c('red','green','blue'))
#' barplot(tmp, col=ColToGrey(c('red','green','blue')))
#'
#' barplot(tmp, col=c('red','#008100','#3636ff'))
#' barplot(tmp, col=ColToGrey(c('red','#008100','#3636ff')))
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

#' open Help Pages for ggplot2
#' @description Open Help Pages for ggplot2
#'
#' \code{gghelp} - Open Hadely Wickham's ggplot2
#' \href{https://ggplot2.tidyverse.org/reference/}{web page}.
#' @param fun string, A particular ggplot function to reference.  Default is the index
#' page.
#' @return Opens a help web page.
#' @examples
#' \dontrun{
#' gghelp()
#' gghelp("theme")
#' ggcook()
#' }
#' @seealso \code{\link[utils]{browseURL}}
#' @author \href{https://github.com/trinker/plotflow}{trinker/plotflow}
#' @rdname help
#' @export
gghelp = function(fun) {
    if(missing(fun)) fun = "" else fun = paste0(fun, ".html")
    browseURL(sprintf("https://ggplot2.tidyverse.org/reference/%s", fun))
}

#' open Help Pages for ggplot2
#' @description Open Help Pages for ggplot2
#'
#' \code{ggcook} - Open Winston Chang's ggplot2
#' \href{http://www.cookbook-r.com/Graphs/}{Cookbook for R page}.
#' @rdname help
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

#' ggplot2 Theme for APA Publications
#' @description A ggplot2 theme with no background and Times New Roman font (legend size not affected).
#' @param plot.box logical.  If \code{TRUE} a full box surrounds the plot area.  If \code{FALSE} only the x and y axis are shown.
#' @param title.size default 20
#' @param lab.size default 18
#' @param text.size default 16
#' @note In order for R (at least on Mac) to recognize Times New Roman font, \href{https://github.com/wch/extrafont/}{extrafont} required
#' @seealso \code{\link[ggplot2]{theme}} \code{\link{theme_apa_nosize}}
#' @author Jerry modified from \href{https://github.com/trinker/plotflow}{trinker/plotflow}
#' @export
theme_apa = function(plot.box = FALSE, title.size = 20, lab.size = 18, text.size = 16){
    .theme_ink('black', plot.box, title.size, lab.size, text.size)
}

#' ggplot2 Theme for APA Publications
#' @description A ggplot2 theme with no background and Times New Roman font (do not change font size).
#' @param plot.box logical.  If \code{TRUE} a full box surrounds the plot area.  If \code{FALSE} only the x and y axis are shown.
#' @note In order for R (at least on Mac) to recognize Times New Roman font, \href{https://github.com/wch/extrafont/}{extrafont} required
#' @seealso \code{\link[ggplot2]{theme}} \code{\link{theme_apa}}
#' @author Jerry modified from \href{https://github.com/trinker/plotflow}{trinker/plotflow}
#' @export
theme_apa_nosize = function(plot.box = FALSE){
    .theme_ink('black', plot.box, lab.face=NULL)
}

#' A ggplot2 theme with no background and no gridlines
#' @param plot.box logical.  If \code{TRUE} a full box surrounds the plot area.  If \code{FALSE} only the x and y axis are shown.
#' @param lab.size default 18
#' @param text.size default 16
#' @examples
#' ggplot(mtcars, aes(factor(cyl))) + geom_bar(fill="white") + theme_black()
#' dat <- data.frame(y = c(austres), time = time(austres))
#' ggplot(dat, aes(time, y)) + scale_x_continuous() +
#'     geom_line(color="lightblue", size=1) + theme_black()
#'
#' \dontrun{
#' library(maps)
#' crimes <- data.frame(state = tolower(rownames(USArrests)), USArrests)
#' states_map <-map_data("state")
#'
#' ggplot(crimes, aes(map_id = state)) +
#'     geom_map(aes(fill = Murder), map = states_map) +
#'     expand_limits(x = states_map$long, y = states_map$lat) +
#'     theme_black() +
#'     scale_fill_gradient(low="grey10", high="white")
#' }
#' @seealso \code{\link[ggplot2]{theme}}
#' @references \url{http://jonlefcheck.net/2013/03/11/black-theme-for-ggplot2-2} \url{https://gist.github.com/jslefche/eff85ef06b4705e6efbc}
#' @author Jon Lefcheck (\url{http://jonlefcheck.net}) Jerry modified from \href{https://github.com/trinker/plotflow}{trinker/plotflow}
#' @export
theme_blackapa = function(plot.box = TRUE, lab.size = 18, text.size = 16) {
    .theme_blackapa(plot.box, lab.size+2, lab.size, text.size)
}

#' A ggplot2 theme with no background and no gridlines
#' @param plot.box logical.  If \code{TRUE} a full box surrounds the plot area.  If \code{FALSE} only the x and y axis are shown.
#' @examples
#' ggplot(mtcars, aes(factor(cyl))) + geom_bar(fill="white") + theme_black()
#' dat <- data.frame(y = c(austres), time = time(austres))
#' ggplot(dat, aes(time, y)) + scale_x_continuous() +
#'     geom_line(color="lightblue", size=1) + theme_black()
#'
#' \dontrun{
#' library(maps)
#' crimes <- data.frame(state = tolower(rownames(USArrests)), USArrests)
#' states_map <-map_data("state")
#'
#' ggplot(crimes, aes(map_id = state)) +
#'     geom_map(aes(fill = Murder), map = states_map) +
#'     expand_limits(x = states_map$long, y = states_map$lat) +
#'     theme_black() +
#'     scale_fill_gradient(low="grey10", high="white")
#' }
#' @seealso \code{\link[ggplot2]{theme}}
#' @references \url{http://jonlefcheck.net/2013/03/11/black-theme-for-ggplot2-2} \url{https://gist.github.com/jslefche/eff85ef06b4705e6efbc}
#' @author Jon Lefcheck (\url{http://jonlefcheck.net}) Jerry modified from \href{https://github.com/trinker/plotflow}{trinker/plotflow}
#' @export
theme_blackapa_nosize = function(plot.box = TRUE) {
    .theme_blackapa(plot.box)
}
