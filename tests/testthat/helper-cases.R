# Every test-*.R lists behaviour cases: name -> function returning plain data (numbers, strings, data frames, printed text).
# golden/<name>.txt holds the accepted result of each one. To cover something new, add a case and record it with
# tools/ezr.sh baseline NAME.

# deprecated functions of other packages fail now, not when a later version removes them
options(lifecycle_verbosity="error", width=200, debug=FALSE)
# lattice writes errors of a panel into the plot instead of failing
lattice::lattice.options(panel.error=NULL)

# results are also written to $EZR_RESULTS if set, that is what gets recorded
test_cases = function(cases) {
    save = function(value, file) dput(value, file, control=c("keepNA","keepInteger","niceNames","showAttributes","digits17"))
    load = function(file) eval(parse(file, encoding="UTF-8", keep.source=FALSE), baseenv())
    results = Sys.getenv("EZR_RESULTS", tempdir())
    lapply(names(cases), function(name) testthat::test_that(name, {
        file = file.path(results, paste0(name, ".txt"))
        # Tukey p values are simulated
        set.seed(1)
        utils::capture.output(value <- suppressWarnings(cases[[name]](), classes="simpleWarning"))
        save(value, file)
        golden = testthat::test_path("golden", paste0(name, ".txt"))
        if (!file.exists(golden)) testthat::fail(paste("no golden result, record it with: tools/ezr.sh baseline", name))
        # both went through a file, so what a file cannot hold does not count as a difference
        else testthat::expect_equal(load(file), load(golden), tolerance=1e-4)
    }))
}

printed = function(expr) {
    out = utils::capture.output(expr)
    trimws(gsub("\033\\[[0-9;]*m", "", out), "right")
}

# evaluates on a throwaway device, so rendering errors count too (png: pdf has no Times New Roman without extrafont)
on_device = function(expr) {
    f = tempfile(fileext=".png")
    grDevices::png(f, width=1200, height=1200)
    dev = grDevices::dev.cur()
    on.exit({grDevices::dev.off(dev); unlink(f)})
    force(expr)
}

drawn = function(p) {
    on_device(suppressMessages(print(p)))
    invisible(p)
}

# what a ggplot shows: computed positions, colours and labels per layer, independent of ggplot2 internals
gg = function(p) {
    suppressMessages(drawn(p))
    keep = c("x","y","ymin","ymax","xmin","xmax","fill","colour","label","shape","group","PANEL","size","linewidth","linetype","alpha")
    layers = lapply(seq_along(p$layers), function(i) {
        d = suppressMessages(ggplot2::layer_data(p, i))
        d = d[intersect(keep, names(d))]
        # random jitter differs by position, only its amount of points matters
        if (inherits(p$layers[[i]]$position, "PositionJitter") || inherits(p$layers[[i]]$geom, "GeomRug")) return(nrow(d))
        # ggplot2 3.4 renamed line size to linewidth, 3.5+ changed which one a layer reports
        d$size = d$linewidth = d$linetype = d$alpha = d$group = NULL
        d[] = lapply(d, function(v) if (is.numeric(v)) signif(as.numeric(v), 5) else as.character(v))
        data.frame(d, row.names=NULL)
    })
    list(title=p$labels$title, layers=layers, history=nchar(p$gghistory) > 0, df=dim(p$df))
}

lat = function(p) {
    drawn(p)
    list(class=class(p), panels=dim(p), x=p$x.limits, y=p$y.limits, ylab=p$ylab$label, xlab=p$xlab$label, points=lapply(p$panel.args, lengths))
}

labelled_df = function() {
    df = data.frame(sex=c(1,2,2,1,NA), score=c(10.5,20,30,40,50), grp=factor(c("a","b","b","c","a")))
    df$sex = ez.labelval(df$sex, c("male"=1,"female"=2))
    df$sex = ez.labelvar(df$sex, "Sex of person")
    df
}
cars2 = function() {df = mtcars; df$cyl = factor(df$cyl); df$am = factor(df$am, labels=c("auto","manual")); df$gear = factor(df$gear); df}

p_apa_grid = function(pe) {
    ps = c(.00001,.0005,.003,.007,.0499,.05,.2,.999,NA)
    g = expand.grid(p.style=c('p','sign','value','star','raw'), digits=2:3, stringsAsFactors=FALSE)
    lapply(seq_len(nrow(g)), function(i) unname(ez.p(ps, g$p.style[i], pe=pe, digits=g$digits[i])))
}
# not exported helpers used above under a safe name
ez.factorlevel_safe = function(x) ez.factordrop(x)
# ez.savet normalizes the path, which has to exist on some systems
ez.savet_new = function(x, f) {file.create(f); ez.savet(x, f)}

# runs lines of code with ezR in a new R, as a script or typed into the console. For what would change or end this one.
run_r = function(..., script=TRUE, dir=tempfile("run")) {
    code = c("suppressPackageStartupMessages(library(ezR))", ...)
    dir.create(dir, showWarnings=FALSE); f = file.path(dir, "script.R"); writeLines(code, f)
    bin = function(x) file.path(R.home("bin"), x)
    out = suppressWarnings(if (script) system2(bin("Rscript"), shQuote(f), stdout=TRUE, stderr=TRUE)
                           else system2(bin("R"), c("--vanilla","--no-echo"), input=code, stdout=TRUE, stderr=TRUE))
    trimws(out)
}

# replaces functions of a package during one test and records their calls
record = function(names, package, value=invisible(NULL), env=parent.frame()) {
    calls = new.env(); calls$list = list()
    fakes = lapply(stats::setNames(names, names), function(n) function(...) {calls$list[[length(calls$list)+1]] = c(list(n), list(...)); value})
    do.call(testthat::local_mocked_bindings, c(fakes, list(.package=package, .env=env)))
    calls
}
