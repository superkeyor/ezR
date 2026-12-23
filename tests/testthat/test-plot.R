test_cases(list(
    palette = function() on_device(list(ez.palette("Zhu",3), ez.palette("Set1",12,"continuous"), length(ez.palette()), ez.palette("matlab1"), color.reverse("red"), col2grey("red"))),
    show = function() on_device({show.shape(); show.line(); show.color(c("red","blue"),"n"); ez.embed(plot(1:3), "topright"); TRUE}),
    bar1 = function() gg(ez.barplot(cars2(),"mpg~cyl",print2scr=FALSE)),
    bar_point = function() gg(ez.barplot(cars2(),"mpg~cyl",print2scr=FALSE,point=TRUE,signif=FALSE,reorder=TRUE,ylimits=c(0,40),color="bw",ylab="Miles",xlab="Cyl")),
    bar2 = function() gg(ez.barplot(cars2(),"mpg~cyl am",print2scr=FALSE)),
    bar3 = function() gg(ez.barplot(cars2(),"mpg~cyl am vs",print2scr=FALSE,legend.position=c(.8,.8))),
    bar_covar = function() gg(ez.barplot(cars2(),"mpg~cyl+wt",print2scr=FALSE)),
    line1 = function() gg(ez.lineplot(cars2(),"mpg~cyl")),
    line2 = function() gg(ez.lineplot(cars2(),"mpg~cyl am")),
    line3 = function() gg(ez.lineplot(cars2(),"mpg~cyl am vs")),
    xyplot = function() {d = data.frame(y=1:8,t=rep(1:2,4),s=factor(rep(1:4,each=2)),g=factor(rep(1:2,each=4)),h=factor(rep(1:2,4))); list(gg(ez.xyplot(d,"y|t,s")), gg(ez.xyplot(d,"y|t g,s")), gg(ez.xyplot(d,"y|t g h,s")))},
    heatmap = function() {d = data.frame(id=c("a","b"),p=c(.1,-.5),q=c(0,1)); list(gg(ez.heatmap(d,"id")), gg(ez.heatmap(d,"id",show.values=TRUE)))},
    corrmap = function() on_device(list(ez.corrmap(mtcars[1:5])$p, ez.corrmap(mtcars,c("mpg","wt"),c("hp","qsec"),type="full")$p)),
    scatterplots = function() on_device({ez.scatterplots(iris,"Species"); ez.scatterplots(mtcars[1:3],ellipses=TRUE,ci=TRUE,lm=TRUE); TRUE}),
    radar = function() list(gg(ez.radarmap(iris,"Species")), gg(ez.radarmap(iris,"Species",facet=TRUE,stats="median")), gg(ez.radarmap(iris,"Species",color=NULL))),
    wherena = function() {out = printed(p <- on_device(ez.wherena(airquality[1:20,]))); list(out[length(out)-2:0], gg(p))},
    scatter = function() list(lat(ez.scatterplot(mtcars,"mpg~wt",print2scr=FALSE)), lat(ez.scatterplot(mtcars,"mpg~wt+hp",print2scr=FALSE,loess=TRUE,type="partial",title="T",xlimits=c(-3,3)))),
    scatter_group = function() lapply(c("mpg~wt|am","mpg~wt||am","mpg~wt|||am","mpg~wt||||am","mpg~wt+hp||am"), function(cmd) lat(ez.scatterplot(cars2(),cmd,print2scr=FALSE))),
    scatter_robust = function() lapply(c("lmrob","rlm"), function(m) lat(ez.scatterplot(mtcars,"mpg~wt",model=m,print2scr=FALSE))),
    rnp = function() lapply(c("lm","rlm","lmrob"), function(m) ezR:::.scatterplot.rnp(mtcars,"mpg","wt",m,"spartial")),
    scatter2 = function() lapply(c("mpg~wt","mpg~wt|am","mpg~wt||am","mpg~wt+hp+qsec","mpg~wt+hp||am"), function(cmd) gg(ez.scatterplot2(cars2(),cmd))),
    countplot1 = function() lapply(c("stack","fill"), function(pos) gg(ez.countplot(cars2(),"cyl",position=pos))),
    countplot = function() lapply(c("cyl|am","cyl|am vs"), function(cmd) lapply(c("stack","fill"), function(pos) gg(ez.countplot(cars2(),cmd,position=pos)))),
    piechart = function() gg(ez.piechart(cars2(),"cyl")),
    hist = function() list(gg(ez.hist(mtcars,"mpg",bins=10)), gg(ez.hist(cars2(),"mpg|am",bins=10,density=TRUE)), gg(ez.hist(mtcars$mpg,bins=5,xline=20))),
    mvi = function() list(gg(ez.mvi(mtcars,"mpg")), gg(ez.mvi(cars2(),"mpg~cyl")), gg(ez.mvi(cars2(),"mpg~cyl am")), gg(ez.mvi(cars2(),"mpg~cyl am vs",violin=FALSE))),
    themes = function() lapply(list(theme_apa(), theme_apa_nosize(TRUE), theme_blackapa(), theme_blackapa_nosize(FALSE)), function(t) {drawn(ggplot2::ggplot(mtcars, ggplot2::aes(wt,mpg)) + ggplot2::geom_point() + t); t$axis.text.x$colour}),
    multiplot = function() on_device({p = ez.lineplot(cars2(),"mpg~cyl"); q = lattice::xyplot(mpg~wt,mtcars); ggmultiplot(p,p,cols=2,title="T"); multiplot(q,q); ggmultiplot(q,q); multiplot(p,p); identical(suppressMessages(ggpass(p)), p$df)})
))

test_that("devices, layout and scaling", {
    f = tempfile(fileext=".pdf"); g = tempfile(fileext=".pdf"); on.exit(unlink(c(f,g)))
    ez.pdfon(f); dev.control("enable"); ez.subplot(2,3); expect_equal(par("mfrow"), c(2,3)); ez.subplot(3,1,arr="col"); expect_equal(par("mfcol"), c(3,1)); plot(1:3)
    expect_match(printed(ez.export(g)), "Image exported", all=FALSE); ez.pdfoff()
    expect_equal(rawToChar(readBin(f,"raw",4)), "%PDF"); expect_equal(rawToChar(readBin(g,"raw",4)), "%PDF"); expect_gt(file.size(g), 1000)
    expect_equal(ez.rescale01(c(-1,0,3,NA)), c(0,.25,1,NA)); expect_equal(ez.rescale01(c(2,4)), c(.5,1)); expect_equal(ez.rescale01("a"), "a")
    expect_match(unlist(RMN), "Times New Roman|TT")
})

test_that("coord_radar draws straight lines", {
    d = data.frame(x=factor(1:4), y=1:4); p = ggplot2::ggplot(d, ggplot2::aes(x,y,group=1)) + ggplot2::geom_path() + coord_radar()
    expect_s3_class(coord_radar(), "CoordPolar"); expect_true(p$coordinates$is_linear()); expect_no_error(drawn(p))
})

test_that("the help pages are those of the function", {
    seen = NULL; old = options(browser=function(url, ...) seen <<- c(seen, url)); on.exit(options(old))
    gghelp("geom_bar"); gghelp(); ggcook()
    expect_equal(seen, c("https://ggplot2.tidyverse.org/reference/geom_bar.html","https://ggplot2.tidyverse.org/reference/","http://www.cookbook-r.com/Graphs/"))
})

test_that("the line of a scatter plot is that of the chosen model", {
    fit = function(m) unname(coef(.scatterplot.ablinemethod(mpg~wt, mtcars, m)))
    expect_equal(fit("lm"), unname(coef(lm(mpg~wt, mtcars)))); expect_equal(fit("rlm"), unname(coef(MASS::rlm(mpg~wt, mtcars, maxit=500))))
    for (m in c("lmrob","lmRob")) expect_equal(fit(m), fit("lm"), tolerance=.15)
})

test_that("colour helpers and gghistory", {
    expect_error(ez.palette("nope"), "not found"); expect_error(ez.palette("Royal1",20,"discrete"), "greater than"); expect_equal(color.reverse("red",back="white"), color.reverse("red"))
    on_device({expect_match(printed(show.color()), "Tips on color", all=FALSE)
        p = ez.barplot(cars2(),"mpg~cyl",print2scr=FALSE); expect_match(printed(h <- gghistory(p)), "ggplot", all=FALSE); expect_equal(h, p$gghistory)})
    on_device({plot(1:3); for (type in c("plt","fig")) {ez.embed(plot(1,1), "bottomleft", inset=.1, type=type); ez.embed(plot(1,1), c(1,2), c(2,3), type=type)}; expect_equal(par("usr")[1], .92)})
})

test_that("the code in gghistory draws the same plot again", {
    cars = cars2()
    plots = list(ez.barplot(cars,"mpg~cyl",print2scr=FALSE), ez.lineplot(cars,"mpg~cyl am"), ez.countplot(cars,"cyl|am",position="stack"), ez.piechart(cars,"cyl"), ez.hist(cars,"mpg|am",bins=9), ez.scatterplot2(cars,"mpg~wt|am"), ez.mvi(cars,"mpg~cyl"))
    plots = c(plots, list(ez.barplot(cars,"mpg~cyl",reorder=TRUE,colors=c("red","blue","green"),print2scr=FALSE), ez.hist(cars$mpg,bins=9), ez.hist(cars,"mpg",density=TRUE,adjust=2), ez.radarmap(iris,"Species"), ez.heatmap(data.frame(id=c("a","b"),p=1:2),"id"), ez.xyplot(cars,"mpg|wt,cyl")))
    # as for a user: only the data, ezR and ggplot2, nothing from inside the functions
    user = list2env(mget(getNamespaceExports("ggplot2"), asNamespace("ggplot2"), inherits=TRUE), parent=globalenv()); user$cars = cars
    for (p in plots) {
        expect_length(p$gghistory, 1); env = new.env(parent=user); on_device(suppressMessages(suppressWarnings(eval(parse(text=p$gghistory), env))))
        a = ggplot2::layer_data(p,1) |> suppressMessages(); b = ggplot2::layer_data(env$pp,1) |> suppressMessages(); num = names(a)[vapply(a,is.numeric,NA)]
        expect_equal(b[num], a[num])
    }
    for (cmd in c("mpg~wt","mpg~wt+hp||am","mpg~wt+hp|||am")) {
        p = ez.scatterplot(cars,cmd,print2scr=FALSE); env = new.env(parent=user); on_device(eval(parse(text=p$gghistory), env)); expect_equal(env$pp$panel.args, p$panel.args); expect_no_error(drawn(env$pp))
    }
})

test_that("options of the plots", {
    cars = cars2()
    expect_equal(ggplot2::layer_data(ez.barplot(cars,"mpg~cyl",reorder=TRUE,reorder.direction="za",print2scr=FALSE))$y |> suppressMessages() |> max(), max(tapply(mtcars$mpg,mtcars$cyl,mean)))
    expect_match(printed(p <- ez.barplot(cars,"mpg~cyl+wt",point=TRUE)), "not adjusted", all=FALSE); expect_no_error(drawn(p))
    expect_no_error(drawn(ez.barplot(cars,"mpg~cyl am",zlab="Gears",legend.box=FALSE,print2scr=FALSE))); for (fc in c("cols","rows","wrap")) expect_no_error(drawn(ez.countplot(cars,"cyl|am vs",position="stack",zlab="Z",facet=fc)))
    expect_no_error(on_device(ez.countplot(cars,"cyl|am",position="both",zlab="Z"))); expect_no_error(on_device(ez.countplot(cars,c("am","vs"),position="stack")))
    expect_no_error(drawn(ez.piechart(cars,"cyl",zlab="Z"))); p = ez.hist(cars,"mpg|am vs",bins=5,zlab="Z"); expect_no_error(drawn(p)); expect_equal(sum(suppressMessages(ggplot2::layer_data(p,1))$count), 32)
    d = aggregate(.~Species, iris, mean); expect_equal(ez.radarmap(d,"Species",stats="none")$df, d); expect_no_error(on_device(ez.corrmap(mtcars[1:4],tl.pos="n")))
})

test_that("ez.scatterplot with several models, limits and a legend title", {
    cars = cars2()
    r = on_device(ez.scatterplot(cars,"mpg~wt",model=c("lm","rlm"),hack=TRUE,print2scr=FALSE)); expect_length(r, 2); expect_lt(nchar(r[[1]]$gghistory), 5000); expect_no_error(parse(text=r[[1]]$gghistory))
    p = ez.scatterplot(cars,"mpg~wt",xlimits=c(0,6),ylimits=c(0,40),xbreaks=c(0,3,6),ybreaks=c(0,20),print2scr=FALSE); expect_equal(p$x.limits, c(0,6)); expect_equal(p$y.limits, c(0,40)); expect_no_error(drawn(p))
    expect_match(printed(p <- ez.scatterplot(cars,"mpg~wt")), "lm\\(mpg~wt\\)", all=FALSE); expect_no_error(drawn(ez.scatterplot(cars,"mpg~wt||am",zlab="Gears",legend.position=c(.1,.9),layout=c(1,1),print2scr=FALSE)))
    printed(l <- on_device(ez.scatterplot2(cars,"mpg~wt|||am"))); expect_length(l, 2); expect_no_error(drawn(l[[1]])); expect_no_error(drawn(ez.scatterplot2(cars,"mpg~wt+hp|am",zlab="Z",title="T")))
})

test_that("options of ez.scatterplots", {
    d = mtcars[1:3]; d$g = factor(mtcars$am)
    for (o in list(list(histogram=FALSE), list(scale=TRUE,stars=FALSE), list(smooth=TRUE,ci=TRUE,jiggle=TRUE,ellipses=TRUE), list(lm=TRUE,cor=FALSE), list(smooth=TRUE,cor=FALSE), list(smooth=FALSE,ellipses=TRUE), list(smoother=TRUE)))
        expect_no_error(on_device(do.call(ez.scatterplots, c(list(d[1:3]), o))))
    expect_no_error(on_device(ez.scatterplots(cbind(d[1:2], ch=rep(c("a","b"),16)))))
})
