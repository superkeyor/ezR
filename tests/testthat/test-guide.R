guide = system.file("guide.md", package="ezR"); text = readLines(guide, encoding="UTF-8")

test_that("the code in the guide works", {
    fence = grepl("^```", text); inside = cumsum(fence) %% 2 == 1 & !fence
    # the code of all blocks in one session, as a reader would run it
    env = new.env(parent=globalenv())
    lattice::lattice.options(panel.error=NULL)
    printed(on_device(for (e in parse(text=text[inside])) {result = withVisible(eval(e, env)); if (result$visible) print(result$value)}))
    folder = env$folder; expect_true(all(file.exists(file.path(folder, c("result.xlsx","plot.png"))))); unlink(file.path(folder, c("result.xlsx","plot.png")))
    expect_equal(sort(unique(as.character(env$d$Smoke))), c("no","yes")); expect_equal(nrow(env$d), nrow(MASS::survey)); expect_equal(sum(is.na(env$d$Smoke)), sum(is.na(MASS::survey$Smoke)))
})

test_that("every function named in the guide exists", {
    named = unique(unlist(regmatches(text, gregexpr("\\bez\\.[A-Za-z0-9.]*[A-Za-z0-9]", text))))
    expect_gt(length(named), 25); expect_equal(setdiff(named, getNamespaceExports("ezR")), character())
})

test_that("what the guide says about the tests is so", {
    d = MASS::survey
    several = function(...) printed(on_device(...))
    r = NULL; out = several(r <- ez.lms(d,"Pulse~Exer",model="lm")); expect_match(out, "3 factor levels", all=FALSE)
    several(r <- ez.lms(d,"Pulse~Height")); expect_true(all(c("p","p.lmrob","p.lmRob","p.rlm") %in% names(r)))
    several(r <- ez.lms(d,c("Pulse","Wr.Hnd"),c("Height","Age"),model="lm")); expect_type(r, "list"); expect_length(r, 2); expect_true(all(vapply(r,nrow,1L)==2))
    several(r <- ez.lms(d,"Pulse",c("Height","Age"),model="lm")); expect_equal(nrow(r), 2); expect_true(all(c("bonferroni","fdr") %in% names(r)))
    expect_length(unique(r$dof), 2)
    old = options(debug=NULL); on.exit(options(old)); local_mocked_bindings(ez.open=function(...) stop("opened")); if (!interactive()) {expect_null(ez.vx(d)); expect_null(ez.xl(d))}
})

test_that("ez.guide prints the guide, finds functions and shows their help", {
    expect_equal(printed(ez.guide())[1], text[1])
    out = printed(found <- ez.guide("outlier")); expect_true("ez.outlier" %in% found); expect_match(out, "^ez.outlier: univariate outlier cleanup$", all=FALSE)
    out = printed(ez.guide("ez.setlabels")); expect_match(out, "valuelabels", all=FALSE); expect_match(printed(ez.guide("zzqx")), "no function")
})
