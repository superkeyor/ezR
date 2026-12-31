test_cases(list(
    palette = function() on_device(list(ez.palette("Default",3), ez.palette("Set1",12,"continuous"), length(ez.palette()), ez.palette("matlab1"), color.reverse("red"), col2grey("red"))),
    show = function() on_device({show.shape(); show.line(); show.color(c("red","blue"),"n"); ez.embed(plot(1:3), "topright"); TRUE}),
    bar1 = function() gg(ez.barplot(cars2(),"mpg~cyl",print2scr=FALSE)),
    bar_point = function() gg(ez.barplot(cars2(),"mpg~cyl",print2scr=FALSE,point=TRUE,signif=FALSE,reorder=TRUE,ylimits=c(0,40),color="bw",ylab="Miles",xlab="Cyl")),
    bar2 = function() gg(ez.barplot(cars2(),"mpg~cyl|am",print2scr=FALSE)),
    bar3 = function() gg(ez.barplot(cars2(),"mpg~cyl|am,vs",print2scr=FALSE,legend.position=c(.8,.8))),
    bar_covar = function() gg(ez.barplot(cars2(),"mpg~cyl+wt",print2scr=FALSE)),
    line1 = function() gg(ez.lineplot(cars2(),"mpg~cyl")),
    line2 = function() gg(ez.lineplot(cars2(),"mpg~cyl|am")),
    line3 = function() gg(ez.lineplot(cars2(),"mpg~cyl|am,vs")),
    xyplot = function() {d = data.frame(y=1:8,t=rep(1:2,4),s=factor(rep(1:4,each=2)),g=factor(rep(1:2,each=4)),h=factor(rep(1:2,4))); list(gg(ez.xyplot(d,"y~t/s")), gg(ez.xyplot(d,"y~t|g/s")), gg(ez.xyplot(d,"y~t|g,h/s")))},
    heatmap = function() {d = data.frame(id=c("a","b"),p=c(.1,-.5),q=c(0,1)); list(gg(ez.heatmap(d,"id")), gg(ez.heatmap(d,"id",show.values=TRUE)))},
    corrmap = function() on_device(list(ez.corrmap(mtcars[1:5])$p, ez.corrmap(mtcars,c("mpg","wt"),c("hp","qsec"),type="full")$p)),
    scatterplots = function() on_device({ez.scatterplots(iris,"Species"); ez.scatterplots(mtcars[1:3],ellipses=TRUE,ci=TRUE,lm=TRUE); TRUE}),
    radar = function() list(gg(ez.radarplot(iris,"Species")), gg(ez.radarplot(iris,"Species",facet=TRUE,stats="median")), gg(ez.radarplot(iris,"Species",color=NULL))),
    wherena = function() {out = printed(p <- on_device(ez.wherena(airquality[1:20,]))); list(out[length(out)-2:0], gg(p))},
    scatter = function() list(lat(ez.scatterplot(mtcars,"mpg~wt",print2scr=FALSE)), lat(ez.scatterplot(mtcars,"mpg~wt+hp",print2scr=FALSE,loess=TRUE,type="partial",title="T",xlimits=c(-3,3)))),
    scatter_group = function() lapply(c("mpg~wt|am","mpg~wt||am","mpg~wt|||am","mpg~wt||||am","mpg~wt+hp||am"), function(cmd) lat(ez.scatterplot(cars2(),cmd,print2scr=FALSE))),
    scatter_robust = function() lapply(c("lmrob","rlm"), function(m) lat(ez.scatterplot(mtcars,"mpg~wt",model=m,print2scr=FALSE))),
    rnp = function() lapply(c("lm","rlm","lmrob"), function(m) Rez:::.scatterplot.rnp(mtcars,"mpg","wt",m,"spartial")),
    scatter2 = function() lapply(c("mpg~wt","mpg~wt|am","mpg~wt||am","mpg~wt+hp+qsec","mpg~wt+hp||am"), function(cmd) gg(ez.scatterplot2(cars2(),cmd))),
    countplot1 = function() lapply(c("stack","fill"), function(pos) gg(ez.countplot(cars2(),"cyl",position=pos))),
    countplot = function() lapply(c("cyl|am","cyl|am,vs"), function(cmd) lapply(c("stack","fill"), function(pos) gg(ez.countplot(cars2(),cmd,position=pos)))),
    piechart = function() gg(ez.piechart(cars2(),"cyl")),
    hist = function() list(gg(ez.hist(mtcars,"mpg",bins=10)), gg(ez.hist(cars2(),"mpg|am",bins=10,density=TRUE)), gg(ez.hist(mtcars$mpg,bins=5,xline=20))),
    violinplot = function() list(gg(ez.violinplot(mtcars,"mpg")), gg(ez.violinplot(cars2(),"mpg~cyl")), gg(ez.violinplot(cars2(),"mpg~cyl|am")), gg(ez.violinplot(cars2(),"mpg~cyl|am,vs",violin=FALSE))),
    themes = function() lapply(list(theme_apa(), theme_apa_nosize(TRUE), theme_blackapa(), theme_blackapa_nosize(FALSE)), function(t) {drawn(ggplot2::ggplot(mtcars, ggplot2::aes(wt,mpg)) + ggplot2::geom_point() + t); t$axis.text.x$colour}),
    multiplot = function() on_device({p = ez.lineplot(cars2(),"mpg~cyl"); q = lattice::xyplot(mpg~wt,mtcars); ggmultiplot(p,p,cols=2,title="T"); multiplot(q,q); ggmultiplot(q,q); multiplot(p,p); identical(suppressMessages(ggpass(p)), p$df)})
))

test_that("devices, layout and scaling", {
    f = tempfile(fileext=".pdf"); g = tempfile(fileext=".pdf"); on.exit(unlink(c(f,g)))
    ez.pdfon(f); dev.control("enable"); ez.subplot(2,3); expect_equal(par("mfrow"), c(2,3)); ez.subplot(3,1,arr="col"); expect_equal(par("mfcol"), c(3,1)); plot(1:3)
    expect_match(printed(ez.export(g)), "Image exported", all=FALSE); ez.pdfoff()
    expect_equal(rawToChar(readBin(f,"raw",4)), "%PDF"); expect_equal(rawToChar(readBin(g,"raw",4)), "%PDF"); expect_gt(file.size(g), 1000)
    expect_equal(ez.rescale01(c(-1,0,3,NA)), c(0,.25,1,NA)); expect_equal(ez.rescale01(c(2,4)), c(.5,1)); expect_equal(ez.rescale01("a"), "a")
    expect_equal(RMN, "Times New Roman")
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
    fit = function(m) unname(coef(.fit.lm(mpg~wt, mtcars, m)))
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
    plots = list(ez.barplot(cars,"mpg~cyl",print2scr=FALSE), ez.lineplot(cars,"mpg~cyl|am"), ez.countplot(cars,"cyl|am",position="stack"), ez.piechart(cars,"cyl"), ez.hist(cars,"mpg|am",bins=9), ez.scatterplot2(cars,"mpg~wt|am"), ez.violinplot(cars,"mpg~cyl"))
    plots = c(plots, list(ez.barplot(cars,"mpg~cyl",reorder=TRUE,colors=c("red","blue","green"),print2scr=FALSE), ez.hist(cars$mpg,bins=9), ez.hist(cars,"mpg",density=TRUE,adjust=2), ez.radarplot(iris,"Species"), ez.heatmap(data.frame(id=c("a","b"),p=1:2),"id"), ez.xyplot(sleep,"extra~group/ID")))
    # as for a user: only the data, Rez and ggplot2, nothing from inside the functions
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

test_that("spaces in a cmd do not matter", {
    cars = cars2(); cars$id = 1:32
    plotted = function(f, cmd, ...) {on_device(suppressMessages(printed(p <- f(cars,cmd,...)))); p}
    same = function(f, cmds, ...) expect_length(unique(lapply(cmds, function(cmd) plotted(f,cmd,...)$gghistory)), 1)
    same(ez.barplot, c("mpg~cyl|am,vs","mpg ~ cyl | am, vs")); same(ez.xyplot, c("mpg~cyl|am/id","mpg ~ cyl | am / id")); same(ez.hist, c("mpg|cyl,am","mpg | cyl, am"))
    same(ez.scatterplot2, c("mpg~wt+hp||am","mpg ~ wt + hp || am")); same(ez.scatterplot, c("mpg~wt|||am","mpg ~ wt ||| am")); same(ez.countplot, list(c("cyl","am"),c(" cyl","am ")), position="stack")
    expect_length(plotted(ez.scatterplot2,"mpg ~ wt ||| am"), 2)
    # x is sorted by its means, also with a second group
    p = ez.barplot(cars,"mpg~cyl|am",reorder=TRUE,print2scr=FALSE); expect_match(p$gghistory, 'ord = c("8", "6", "4")', fixed=TRUE)
})

test_that("regression lines of ez.scatterplot have a confidence band in their color", {
    for (cmd in c("mpg~wt","mpg~wt|am","mpg~wt||am","mpg~wt+hp")) expect_match(on_device(ez.scatterplot(cars2(),cmd,model="lm",print2scr=FALSE))$gghistory, 'se = TRUE, lwd = 3, lty = 1, col = "#BE1B22"', fixed=TRUE)
    # the band is that of predict, and ends with the points
    drawn = list(); local_mocked_bindings(panel.polygon=function(x, y, ...) drawn$band <<- list(x,y), panel.lines=function(x, y, ...) drawn$line <<- list(x,y),
        current.panel.limits=function(...) list(xlim=c(0,9),ylim=c(0,40)), .package="lattice")
    .scatterplot.line(c(mtcars$wt,NA,1), c(mtcars$mpg,1,Inf))
    at = seq(min(mtcars$wt),max(mtcars$wt),length.out=100); expected = predict(lm(mpg~wt,mtcars), data.frame(wt=at), se.fit=TRUE)
    expect_equal(drawn$line, list(at,expected$fit)); expect_equal(drawn$band[[2]][1:100], expected$fit-qnorm(.975)*expected$se.fit)
    drawn = list(); .scatterplot.line(mtcars$wt, mtcars$mpg, se=FALSE); expect_named(drawn, "line")
    expect_null(.scatterplot.line(NA_real_, 1))
})

test_that("mpg~wt||||am has a panel for all and one for each group, on the same axes", {
    p = on_device(ez.scatterplot(mtcars,"mpg~wt||||am",print2scr=FALSE))
    expect_equal(p$condlevels[[1]], c("0+1","0","1")); expect_equal(dim(p), 3); expect_equal(unname(p$packet.sizes), c(32,19,13)); expect_length(p$x.limits, 2)
})

test_that("options of the plots", {
    cars = cars2()
    expect_equal(ggplot2::layer_data(ez.barplot(cars,"mpg~cyl",reorder=TRUE,reorder.direction="za",print2scr=FALSE))$y |> suppressMessages() |> max(), max(tapply(mtcars$mpg,mtcars$cyl,mean)))
    expect_match(printed(p <- ez.barplot(cars,"mpg~cyl+wt",point=TRUE)), "not adjusted", all=FALSE); expect_no_error(drawn(p))
    expect_no_error(drawn(ez.barplot(cars,"mpg~cyl|am",zlab="Gears",legend.box=FALSE,print2scr=FALSE))); for (fc in c("cols","rows","wrap")) expect_no_error(drawn(ez.countplot(cars,"cyl|am,vs",position="stack",zlab="Z",facet=fc)))
    expect_no_error(on_device(ez.countplot(cars,"cyl|am",position="both",zlab="Z"))); expect_no_error(on_device(ez.countplot(cars,c("am","vs"),position="stack")))
    # the names of the bars are at the axis, "fill" is horizontal
    for (apa in c(TRUE,FALSE)) for (axis in c("x","y")) {
        p = ez.countplot(cars,"cyl|am",position=if (axis=="x") "stack" else "fill",theme.apa=apa)
        expect_false(ggplot2::is_theme_element(ggplot2::calc_element(paste0("axis.text.",axis), ggplot2::theme_grey()+p$theme), "blank"))
    }
    expect_no_error(drawn(ez.piechart(cars,"cyl",zlab="Z"))); p = ez.hist(cars,"mpg|am,vs",bins=5,zlab="Z"); expect_no_error(drawn(p)); expect_equal(sum(suppressMessages(ggplot2::layer_data(p,1))$count), 32)
    d = aggregate(.~Species, iris, mean); expect_equal(ez.radarplot(d,"Species",stats="none")$df, d); expect_no_error(on_device(ez.corrmap(mtcars[1:4],tl.pos="n")))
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

test_that("the type of a group column does not matter: numbers, text and factors give the same plot", {
    d = mtcars[c("mpg","cyl","am","vs","gear")]; f = d; f[-1] = lapply(f[-1], factor)
    # without the names of the groups, positions and colors only
    same = function(plot) expect_equal(plot(d), plot(f))
    same(function(d) gg(ez.barplot(d,"mpg~cyl",print2scr=FALSE))); same(function(d) gg(ez.barplot(d,"mpg~cyl|am"))); same(function(d) gg(ez.barplot(d,"mpg~cyl|am,vs")))
    same(function(d) gg(ez.countplot(d,"cyl|am",position="stack"))); same(function(d) gg(ez.countplot(d,"cyl|am,vs",position="fill"))); same(function(d) gg(ez.countplot(d,c("am","vs"),position="stack")))
    same(function(d) gg(ez.piechart(d,"cyl"))); same(function(d) gg(ez.hist(d,"mpg|am"))); same(function(d) gg(ez.hist(d,"mpg|am,vs")))
    same(function(d) gg(ez.radarplot(d[1:2],"cyl")))
    # x of a line stays a number, 4 to 6 is as far as 6 to 8
    p = gg(ez.lineplot(transform(d,cyl=ifelse(cyl==8,20,cyl)),"mpg~cyl|am")); expect_equal(sort(unique(p$layers[[1]]$x)), c(4,6,20)); expect_length(unique(p$layers[[1]]$colour), 2)
})

test_that("brackets of ez.barplot have the p of their own pair, however p is written", {
    d = transform(mtcars, cyl=factor(cyl)); m = TukeyHSD(aov(mpg~cyl,d))$cyl[,"p adj"]    # 6-4, 8-4, 8-6
    brackets = function(...) {b = ez.barplot(d,"mpg~cyl",print2scr=FALSE,...); b = suppressMessages(on_device(ggplot2::layer_data(b,3))); b = unique(b[b$x!=b$xend,c("x","xend","annotation")]); stats::setNames(as.character(b$annotation), paste(b$x,b$xend))}
    third = sub("^0","",sprintf("%.3f",m[["8-6"]])); expect_equal(brackets(p.style="sign",pe=FALSE), c("1 2"="< .001","1 3"="< .0001","2 3"=paste("=",third)))
    expect_equal(brackets(p.style="p",pe=FALSE), c("1 2"="p < .001","1 3"="p < .0001","2 3"=paste("p =",third))); expect_equal(brackets(), c("1 2"="***","1 3"="****","2 3"="*"))
    expect_equal(brackets(comparisons=list(c("8","6"))), c("2 3"="*")); expect_equal(brackets(comparisons=list(c(1,3),c(1,2))), c("1 3"="****","1 2"="***"))
    expect_error(ez.barplot(d,"mpg~cyl",print2scr=FALSE,comparisons=list(c("4","5"))), "4, 6, 8")
})

test_that("ez.countplot of several variables shows the values of all of them", {
    d = data.frame(a=factor(c("x","y","y")), b=factor(c("z","z","y"))); p = ez.countplot(d,c("a","b"),position="stack")
    expect_equal(as.character(p$data$theValue), c("x","y","y","z")); expect_equal(p$data$n, c(1,2,1,2)); expect_no_error(drawn(p))
})

test_that("options that had no effect or failed", {
    m = cbind(id=letters[1:3], as.data.frame(cor(mtcars[1:3]))); size = function(p) c(p$theme$axis.text.x$size, p$theme$axis.text.y$size)
    expect_equal(size(ez.heatmap(m,"id",xsize=2,ysize=.5)), c(32,8)); expect_equal(size(ez.heatmap(m,"id")), c(16,16)); expect_equal(Rez:::.heatmap.text(c(0,.001,-.5,NA)), c("0","<.01","-.5",""))
    r = on_device(ez.corrmap(mtcars[1:4],type="full",diag=TRUE)); expect_equal(unname(diag(r$r)), rep(1,4))
    # default type and diag: all pairs of the two sets
    r = on_device(ez.corrmap(mtcars,"mpg",c("wt","hp"))); expect_equal(as.vector(r$r), as.vector(cor(mtcars$mpg,mtcars[c("wt","hp")])))
    # more groups than the shapes of ggplot2
    d = mtcars; d$g = factor(rep(1:8,4)); d$t = rep(1:2,each=16)
    expect_length(unique(suppressMessages(on_device(ggplot2::layer_data(ez.scatterplot2(d,"mpg~wt|g"),1)))$shape), 8); expect_length(unique(gg(ez.lineplot(d,"mpg~t|g"))$layers[[1]]$shape), 8); expect_false(anyNA(ez.scatterplot(d,"mpg~wt|g",print2scr=FALSE)$panel.args.common$pch))
    # a single group has no p
    expect_match(gg(ez.violinplot(transform(d,g="a"),"mpg~g"))$title, "N.A.", fixed=TRUE)
})

test_that("ez.violinplot writes n and M next to their own group", {
    b = suppressMessages(on_device(ggplot2::ggplot_build(ez.violinplot(mtcars,"mpg~am|cyl",facet="rows"))$data)); text = Filter(function(l) "label" %in% names(l), b)
    for (l in text) expect_equal(l$x, as.numeric(l$group)-.45, ignore_attr=TRUE)
})

test_that("ez.barplot with a covariate accepts any names of columns", {
    d = transform(mtcars, my.group=factor(cyl), my_group=factor(cyl))
    for (cmd in c("mpg~my.group+wt","mpg~my_group+wt")) {expect_s3_class(pp <- ez.barplot(d,cmd,print2scr=FALSE), "ggplot"); expect_length(gg(pp)$layers[[1]]$x, 3)}
})

test_that("n.type means the same in all plots of counts", {
    text = function(p) unique(ggplot2::layer_data(p, 2)$label); d = data.frame(x=c("a","a","a","b"), z="k")
    plots = list(function(t) ez.piechart(d,"x",n.type=t), function(t) ez.countplot(d,"z|x",position="stack",n.type=t), function(t) ez.countplot(d,"z|x",position="fill",n.type=t))
    for (p in plots) {expect_setequal(as.character(text(p("n"))), c("(3)","(1)")); expect_match(text(p("pct")), "^[0-9.]+ ?%$"); expect_match(text(p("n.pct")), "^[31] \\([0-9.]+ ?%\\)$"); expect_match(text(p("pct.n")), "^[0-9.]+ ?% \\([31]\\)$")}
    expect_equal(text(ez.countplot(d,"z|x",position="stack")), text(plots[[2]]("n.pct"))); expect_equal(text(ez.countplot(d,"z|x",position="fill")), text(plots[[3]]("pct.n")))
})
