# The image is left in the results of the test machine (tools/results/MACHINE/gallery.png), to look at after an upgrade
test_that("ez.gallery draws an example of every plot", {
    f = file.path(Sys.getenv("EZR_RESULTS", tempdir()), "gallery.png"); dev = dev.list()
    expect_no_warning(out <- printed(ez.gallery(f, open=FALSE))); expect_match(out, "^[0-9]+ plots in"); expect_gte(as.numeric(sub(" .*","",out)), length(ezR:::.gallery))
    expect_identical(dev.list(), dev); img = png::readPNG(f); expect_equal(dim(img)[2], 6*640)
})

test_that("no plot function is missing in ez.gallery", {
    # ez.regressions is ez.lms, fisher.posthoc has a variable named pairs
    ns = asNamespace("ezR"); draws = Filter(function(n) {
        f = ns[[n]]; is.function(f) && ("plot" %in% names(formals(f)) || any(c(".plot","pairs","corrplot",".vi.plot",".missmap","rect") %in% all.names(body(f))))
    }, getNamespaceExports("ezR"))
    shown = unlist(lapply(ezR:::.gallery, function(code) all.names(str2lang(code)))); expect_equal(setdiff(draws, c(shown,"ez.regressions","fisher.posthoc")), character())
})

test_that("ez.gallery of some plots, and with a plot that fails", {
    f = tempfile(fileext=".png"); on.exit(unlink(f)); printed(ez.gallery(f,"pie",width=300,height=200,open=FALSE)); expect_equal(dim(png::readPNG(f))[2:1], c(300,248))
    expect_error(ez.gallery(f,"nothing like this"), "no example"); expect_error(ez.gallery("a.pdf"), "png")
    local_mocked_bindings(ez.piechart=function(...) stop("broken"), .package="ezR"); expect_warning(printed(ez.gallery(f,"pie",open=FALSE)), "ez.piechart.* failed: broken")
})
