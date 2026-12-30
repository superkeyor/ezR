# all plots in one image

# One line of code for each kind of plot, as a user would write it. d is MASS::survey, r a correlation matrix.
# To show a new plot function, add a line. A test checks that no plot function is missing.
.gallery = c(
    'ez.barplot(d,"Height~Exer")',
    'ez.barplot(d,"Height~Exer",point=TRUE,reorder=TRUE)',
    'ez.barplot(d,"Height~Exer+Age")',
    'ez.barplot(d,"Height~Exer|Sex")',
    'ez.barplot(d,"Height~Exer|Sex,W.Hnd")',
    'ez.lineplot(d,"Pulse~Exer")',
    'ez.lineplot(d,"Pulse~Exer|Sex")',
    'ez.lineplot(d,"Pulse~Exer|Sex,W.Hnd")',
    'ez.lineplot(d,"Pulse~Exer|Sex",theme.apa=FALSE) + theme_blackapa()',
    'ez.xyplot(sleep,"extra~group/ID")',
    'ez.violinplot(d,"Height")',
    'ez.violinplot(d,"Height~Exer")',
    'ez.violinplot(d,"Height~Exer|Sex")',
    'ez.hist(d,"Height",bins=20)',
    'ez.hist(d,"Height|Sex",bins=20)',
    'ez.hist(d,"Height|Sex",density=TRUE)',
    'ez.countplot(d,"Exer|Sex")',
    'ez.countplot(d,"Exer|Sex,W.Hnd",position="fill")',
    'ez.piechart(d,"Exer")',
    'ez.scatterplot(d,"Wr.Hnd~Height")',
    'ez.scatterplot(d,"Wr.Hnd~Height+Age",loess=TRUE)',
    'ez.scatterplot(d,"Wr.Hnd~Height|Sex")',
    'ez.scatterplot(d,"Wr.Hnd~Height||Sex")',
    'ez.scatterplot(d,"Wr.Hnd~Height|||Sex")',
    'ez.scatterplot(d,"Wr.Hnd~Height||||Sex")',
    'ez.scatterplot2(d,"Wr.Hnd~Height",rug=TRUE)',
    'ez.scatterplot2(d,"Wr.Hnd~Height|Sex")',
    'ez.scatterplot2(d,"Wr.Hnd~Height||Sex",ellipse=TRUE)',
    'ez.scatterplots(d[c("Wr.Hnd","NW.Hnd","Height")])',
    'ez.scatterplots(iris,"Species",lm=TRUE,ci=TRUE)',
    'ez.corrmap(mtcars)',
    'ez.heatmap(data.frame(id=rownames(r),r),"id",show.values=TRUE)',
    'ez.radarplot(iris,"Species")',
    'ez.wherena(d)',
    'ez.maxnp(d)',
    'ez.vi(d$Pulse)',
    'ez.outlier(d$Pulse,plot=TRUE)',
    'ez.boxcox(d$Age)',
    'ez.lms(mtcars,"mpg",c("wt","hp","qsec","drat"),model="lm",plot=TRUE)',
    'ez.anovas1b(d,c("Height","Pulse","Wr.Hnd"),"Exer",plot=TRUE)',
    'ez.logistics(mtcars,"am",c("wt","hp","qsec"),plot=TRUE)',
    'ez.fishers(d,c("Sex","W.Hnd","Fold"),"Exer",plot=TRUE)',
    'ez.palette()',
    'show.color(ez.palette("Zhu"),"Zhu")',
    'show.shape()',
    'show.line()'
)

#' all kinds of plots of Rez in one image
#' @description draws an example of every plot function into one png image, each with its code above it
#' @param path path of the png image. NULL=a temporary file, which is gone when R quits
#' @param pattern only examples with this (regular expression) in their code, eg, "bar", "scatter". NULL=all
#' @param cols number of columns
#' @param width,height size of each plot in pixels
#' @param open whether to open the image
#' @return the path of the image, invisibly
#' @note In the code of the examples, d is \code{MASS::survey} and r is \code{cor(mtcars[1:6])}
#' @examples
#' \dontrun{
#' ez.gallery()                                    # all, only to look at
#' ez.gallery('gallery.png')                       # all, in the current folder
#' }
#' ez.gallery(file.path(tempdir(),'scatter.png'), 'scatter', cols=3)
#' @export
ez.gallery = function(path=NULL, pattern=NULL, cols=6, width=640, height=480, open=interactive()) {
    if (is.null(path)) path = tempfile('gallery', fileext='.png')
    if (tolower(tools::file_ext(path))!='png') stop('path must be a png image')
    codes = if (is.null(pattern)) .gallery else grep(pattern, .gallery, value=TRUE)
    if (length(codes)==0) stop(sprintf('no example with: %s', pattern))

    folder = tempfile('gallery'); dir.create(folder); on.exit(unlink(folder,recursive=TRUE))
    # lattice would draw the errors instead of telling them
    old = lattice::lattice.getOption('panel.error'); lattice::lattice.options(panel.error=NULL)
    on.exit(lattice::lattice.options(panel.error=old), add=TRUE)

    survey = NULL; utils::data('survey', package='MASS', envir=environment())
    # an example may draw more than one page
    tiles = lapply(seq_along(codes), function(i) {
        prefix = sprintf('plot%03d_',i)
        png(file.path(folder,paste0(prefix,'%02d.png')), width=width, height=height); dev = dev.cur()
        env = list2env(list(d=survey, r=cor(datasets::mtcars[1:6])), parent=environment(ez.gallery))
        problem = tryCatch({
            utils::capture.output(suppressMessages(suppressWarnings({
                result = withVisible(eval(str2lang(codes[i]), env))
                if (result$visible && inherits(result$value,c('ggplot','trellis'))) print(result$value)
            })))
            NULL
        }, error=function(e) conditionMessage(e))
        dev.off(dev)
        pages = list.files(folder, paste0('^',prefix), full.names=TRUE)
        if (!is.null(problem)) {
            warning(sprintf('%s failed: %s', codes[i], problem), call.=FALSE)
            pages = NA
        }
        data.frame(code=codes[i], page=pages)
    })
    tiles = do.call(rbind, tiles)

    cols = min(cols,nrow(tiles)); rows = ceiling(nrow(tiles)/cols); header = 48
    png(path, width=cols*width, height=rows*(height+header)); sheet = dev.cur()
    on.exit(if (sheet %in% dev.list()) dev.off(sheet), add=TRUE)
    grid::grid.newpage()
    for (i in seq_len(nrow(tiles))) {
        left = ((i-1)%%cols)/cols; top = 1-((i-1)%/%cols)/rows
        grid::pushViewport(grid::viewport(x=left, y=top, width=1/cols, height=1/rows, just=c('left','top')))
        code = paste(strwrap(gsub(',',', ',tiles$code[i],fixed=TRUE), floor(width/9)), collapse='\n')
        grid::grid.text(code, x=grid::unit(8,'points'), y=grid::unit(1,'npc')-grid::unit(8,'points'), just=c('left','top'), gp=grid::gpar(fontfamily='mono',fontsize=13,col='#1F4E79',lineheight=1))
        if (is.na(tiles$page[i])) grid::grid.text('failed', gp=grid::gpar(col='red',fontsize=24))
        else grid::grid.raster(png::readPNG(tiles$page[i]), y=0, width=.98, height=height/(height+header), just='bottom')
        grid::grid.rect(gp=grid::gpar(fill=NA,col='grey80'))
        grid::popViewport()
    }
    dev.off(sheet)
    path = normalizePath(path)
    cat(sprintf('%d plots in %s\n', nrow(tiles), path))
    if (open) ez.open(path)
    return(invisible(path))
}
