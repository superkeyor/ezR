# Labels in every function that takes data: each one is in one of the lists below, or the last test fails.
# To cover a new function, add a call with d to the list that says what it should do with labels.
set.seed(7); n = 60
d = data.frame(id=1:n, sex=sample(1:2,n,TRUE), grp=factor(sample(1:3,n,TRUE)), txt=sample(c("f","m"),n,TRUE), age=round(runif(n,20,60)), score=round(rnorm(n,50,10),1), hit=sample(0:1,n,TRUE))
bare = d
d$sex = ez.labelval(d$sex, c(male=1,female=2)); d$grp = ez.labelval(d$grp, c(low=1,mid=2,high=3)); d$txt = ez.labelval(d$txt, c(Fem="f",Mal="m")); d$hit = ez.labelval(d$hit, c(no=0,yes=1))
d = ez.labelvar(d, c("Sex of person"="sex","Group"="grp","Text"="txt","Age in years"="age","Test score"="score","Success"="hit"))
coded = c("sex","grp","txt","hit")

# the value of a call, without what it prints or plots. text=TRUE: what it prints, if it returns nothing
value = function(call, d, text=FALSE) {
    env = list2env(list(d=d), parent=environment(ez.lms))
    out = printed(v <- suppressMessages(suppressWarnings(on_device(eval(call,env)))))
    if (text && is.null(v)) out else v
}
title = function(call) substr(paste(deparse(call),collapse=" "), 1, 90)

# a new data frame, with the labels of all columns that it still has
keep = alist(
    ez.select(d, age>30), ez.sort(d, age), ez.unique(d), ez.compute(d, new=age+1), left_join(d, data.frame(id=1:5,z=1:5)), ez.split(d, sex),
    ez.duplicated(d, "age", value=TRUE), ez.notduplicated(d, "age", value=TRUE), ez.duplicated(rbind(d["sex"],d["sex"]), value=TRUE), ez.dropna(d), ez.dropna(d, "age"), ez.colrm(d, "age"), ez.append(d, d[1,]),
    ez.match(d, "id", c(9,3,5)), ez.match(d, "id", c(9,3,5), all=TRUE), ez.colorder(d, rev(names(d))), ez.colorder(d, "score first"), ez.reindex(d),
    ez.colrn(d), ez.colrn(d, tolower), ez.colrn(d, c("id"="ID")), ez.colrn(d, names(d)),
    ez.replace(d, "age", 30, 31), ez.replacewhen(d, age=30, score=1), ez.outlier(d, "score", fillout="na"), ez.zresidize(d, "score", "age"), ez.scale(d, "score"), ez.boxcox(d, "score"),
    ez.num(d), ez.2na(d$sex), ez.2na(d), ez.trim(d), ez.strreplace(d$txt, "zz", "y"), ez.regexprep(d$txt, "zz", "y"), ez.regexprepi(d$txt, "zz", "y"), ez.date(d$age),
    ez.2factor(d), ez.2value(d[names(d)!="txt"]), ez.2char(d), ez.round(d$sex), ez.floor(d$sex), ez.ceil(d$sex), ez.fix(d$sex), ez.factordrop(d), ez.factorder(d, "grp", "za"), ez.num(d, "grp", force=TRUE), ez.recode(d, "age", "Lo:40->1;else->2", keep.old=TRUE),
    ez.labelcp(d[1:9,], d), ez.2long(d, "id", "time", list(value=c("age","score"))),
    # files: what is read again
    {f = tempfile(fileext=".sav"); ez.saves(d,f); ez.reads(f)}, {f = tempfile(fileext=".rds"); ez.saver(d,f); ez.readr(f)}, {f = tempfile(fileext=".RData"); ez.savep(d,f); ez.readp(f)}
)
test_that("functions that keep labels", {
    for (call in keep) {
        r = value(call, d)
        if (!is.data.frame(r)) {
            v = if (is.null(ez.labelval(r))) d$age else if ("male" %in% ez.labelval(r)) d$sex else d$txt
            expect_equal(ez.labelvar(r), ez.labelvar(v), info=title(call)); expect_equal(ez.labelval(r), ez.labelval(v), info=title(call)); next
        }
        same = intersect(names(r), setdiff(names(d),"id")); expect_gt(length(same), 0, label=title(call))
        expect_equal(ez.labelvar(r)[same], ez.labelvar(d)[same], info=title(call)); expect_equal(ez.labelval(r)[same], ez.labelval(d)[same], info=title(call))
        # and each row has still its own
        id = intersect(c("id","ID"), names(r)); if (!length(id)) next
        at = match(r[[id]], d$id); expect_false(anyNA(at), label=title(call))
        for (col in intersect(coded,same)) expect_equal(as.character(ez.2label(r[[col]])), as.character(ez.2label(d[[col]]))[at], info=paste(title(call),col))
    }
})

# the values are new, so value labels go and the variable label stays
renew = alist(
    sex = ez.recode(d, "sex", "1=5;2=6"), sex = ez.2label(d), grp = ez.2label(d, "grp"), txt = ez.colvalues(d, "txt"), grp = ez.factorname(d, "grp", c("a","b","c")),
    sex = ez.scale(d, "sex"), sex = ez.z(d, "sex"), sex = ez.zresidize(d, "sex", "age"), sex = ez.boxcox(d, "sex"), sex = ez.compute(d, sex=ez.rescale01(sex)), sex = ez.labelval(d, "")
)
test_that("functions that make new values remove value labels, but keep the variable label", {
    for (i in seq_along(renew)) {
        r = value(renew[[i]], d); col = names(renew)[i]
        expect_null(ez.labelval(r[[col]]), info=title(renew[[i]])); expect_equal(ez.labelvar(r[[col]]), ez.labelvar(d[[col]]), info=title(renew[[i]]))
    }
})

# text and files that cannot hold labels
lose = alist(ez.str(d), {f = tempfile(fileext=".csv"); ez.savet(d,f); ez.readt(f)}, {f = tempfile(fileext=".xlsx"); ez.savex(d,f); ez.readx(f)}, {f = tempfile(fileext=".xlsx"); ez.savexlist(list(a=d),f); ez.readx(f)})
test_that("functions that cannot keep labels leave none", {
    for (call in lose) {r = value(call, d); expect_null(ez.labelvar(r), info=title(call)); expect_null(unlist(ez.labelval(r)), info=title(call)); expect_equal(as.character(r$sex), as.character(bare$sex), info=title(call))}
    # a vector is saved as one row, also with labels
    f = tempfile(fileext=".mat"); on.exit(unlink(f)); sex = d$sex; ez.savem("sex",f); expect_equal(R.matlab::readMat(f)$sex, t(bare$sex))
})

# results do not depend on labels
same = alist(
    ez.lms(d, "score~age", model="lm"), ez.lms(d, "score~age+sex|grp", model="lm"), ez.lms(d, c("score","age"), c("sex","hit"), plot=TRUE), ez.anovas1b(d, "score", "sex"), ez.anovas1b(d, "score", c("grp","txt"), covar="age", plot=TRUE),
    ez.logistics(d, "sex", c("age","score"), plot=TRUE), ez.logistics(d, "hit~age+sex"), ez.fishers(d, "sex", c("grp","txt"), plot=TRUE), ez.r(d[c("age","score","sex")]), {f = tempfile(fileext=".xlsx"); ez.corrmatrix(d[c("age","score","sex")],f)},
    ez.table(d, "sex", "grp"), ez.table2(d, sex, grp), fisher.posthoc(table(d$sex,d$grp)), ez.maxnp(d), ez.count(d), ez.count(d$sex, 1), ez.countif(d["sex"], ".>1"), ez.compare(d$sex, d$hit), ez.se(d$sex), ez.sd(d$sex),
    ez.duplicated(d, "sex"), ez.notduplicated(d, "sex"), ez.coalesce(ez.labelcp(d$sex[d$sex==1],d$sex)), ez.outlier(d$score), round2(d$sex, 0), setdiff2(d$sex, d$hit),
    ez.barplot(d, "score~sex"), ez.barplot(d, "score~grp|sex"), ez.lineplot(d, "score~grp|sex"), ez.xyplot(d, "score~sex/id"), ez.countplot(d, "sex|grp"), ez.piechart(d, "sex"), ez.hist(d, "score|sex"), ez.violinplot(d, "score~sex"),
    ez.scatterplot(d, "score~age"), ez.scatterplot(d, "score~age|sex"), ez.scatterplot2(d, "score~age|sex"), ez.corrmap(d[c("age","score","hit")]), ez.heatmap(d[c("id","age","score")], "id"),
    ez.radarplot(d[c("grp","age","score","hit")], "grp"), ez.wherena(d), ez.2wide(ez.2long(d[c("id","age","score")],"id","time",list(value=c("age","score"))), "id", "time", "value"),
    ez.vv(d$sex), ez.vc(d$txt), ez.find(d$sex==1), ez.len(d$sex), ez.size(d), ez.colsel(d, "sex:age"), ez.colnames(d), ez.rownames(d), ez.transpose(d[c("age","score")]),
    is.empty(d$txt), is.numericlike(d$sex), is.date(d$age), is.datelike(d$txt), ez.quoted(d$txt), ez.strcomp(d$txt, "f"), ez.regexp(d$txt, "f"), ez.regexpi(d$txt, "F"), ez.repmat(d$sex, 2), ez.reshape(d$sex, 6, 10), ez.print(d$sex), ez.time(d$age)
)
# what is compared: of a plot what it shows, of all others the values, also those within lists, without attributes.
# The tables have the variable labels in ylbl and xlbl, which are checked below
plain = function(r) {
    if (inherits(r,"ggplot")) return(plain(gg(r)[c("layers","df")]))
    if (inherits(r,"trellis")) return(plain(lat(r)[c("panels","points")]))
    # several plots in one: all numbers in the panels, eg, positions. Around them are the axis titles, which show the labels
    if (inherits(r,"gtable")) {
        numbers = function(g) {v = suppressWarnings(as.numeric(unlist(plain(unclass(g))))); v[!is.na(v)]}
        return(unlist(lapply(seq_along(r$grobs), function(i) if (inherits(r$grobs[[i]],"gtable")) plain(r$grobs[[i]]) else if (grepl("^panel",r$layout$name[i])) numbers(r$grobs[[i]]))))
    }
    if (is.factor(r)) return(as.character(r))
    if (is.data.frame(r)) r = r[setdiff(names(r),c("ylbl","xlbl"))]
    if (is.list(r)) return(lapply(unclass(r), plain))
    if (is.atomic(r)) as.vector(r) else NULL
}
test_that("results are the same with and without labels", {
    for (call in same) {set.seed(1); a = plain(value(call,d,TRUE)); set.seed(1); b = plain(value(call,bare,TRUE)); expect_gt(length(unlist(b)), 0, label=title(call)); expect_equal(a, b, info=title(call))}
})

test_that("ez.scatterplots draws the same picture with and without labels", {
    picture = function(d) {f = tempfile(fileext=".png"); on.exit(unlink(f)); grDevices::png(f); ez.scatterplots(d[c("age","score","sex")]); grDevices::dev.off(); readBin(f, "raw", file.size(f))}
    expect_gt(length(picture(d)), 5000); expect_identical(picture(d), picture(bare))
})

test_that("tables and overviews show labels", {
    tables = alist("Test score"=ez.lms(d,"score~sex",model="lm"), "Test score"=ez.anovas1b(d,"score","sex"), Success=ez.fishers(d,"hit","sex"), Success=ez.logistics(d,"hit~sex"))
    for (i in seq_along(tables)) {r = value(tables[[i]], d); expect_equal(as.character(c(r$ylbl,r$xlbl)), c(names(tables)[i],"Sex of person"), info=title(tables[[i]]))}
    r = value(quote(ez.vx(d,path=tempfile(fileext=".xlsx"))), d); expect_equal(r$col$varlbl[2:7], unname(ez.labelvar(d))[2:7]); expect_match(r$col$counts_levels_view1[2], "1[male], 2[female]", fixed=TRUE)
    expect_match(printed(ez.vi(d$sex,plot=FALSE)), "male", all=FALSE); expect_match(printed(ez.describe(d["score"])), "score : Test score", all=FALSE)
})

test_that("ez.2label says that there are no value labels, and only then", {
    says = function(...) any(grepl("no value labels", printed(...)))
    expect_true(says(ez.2label(bare))); expect_true(says(ez.2label(d,"age"))); expect_true(says(ez.2label(bare$sex))); expect_false(says(ez.2label(bare,print2scr=FALSE)))
    expect_false(says(ez.2label(d))); expect_false(says(ez.2label(d$grp))); expect_equal(value(quote(ez.2label(d)),bare), bare)
    # other functions that use it do not say so
    f = tempfile(fileext=".sav"); on.exit(unlink(f)); ez.saves(bare,f); expect_false(says(ez.reads(f,labels="text")))
    local_mocked_bindings(ez.open=function(...) NULL, ez.sleep=function(...) NULL); expect_false(says(ez.vx(bare,debug=TRUE,overview=FALSE)))
})

test_that("what the help of ez.labelvar says about other packages and base R", {
    has = function(r) !is.null(ez.labelval(r$sex)) && !is.null(ez.labelvar(r$age))
    for (r in list(d[d$age>30,], subset(d,age>30), d[order(d$age),], head(d), merge(d,data.frame(id=1:5)), na.omit(replace(d,cbind(1,5),NA)))) expect_false(has(r))
    for (r in list(dplyr::filter(d,age>30), dplyr::slice(d,1:10), dplyr::arrange(d,age), dplyr::left_join(d,data.frame(id=1:5),by="id"), ez.dropna(d))) expect_true(has(r))
    expect_null(ez.labelval(rbind(d,d)$grp)); expect_true(has(rbind(d,d))); expect_false(has(dplyr::bind_rows(d,d))); expect_true(has(ez.labelcp(dplyr::bind_rows(d,d),d)))
})

test_that("every function that takes data is in one of the lists", {
    # not about the values of a data set
    other = c("ez.flipflop","ez.strrev","show.color","ez.typeof","not","%!in%",".scatterplot.line",".scatterplot.rnp",".scatterplot2.rnp",".count.pct")
    ns = asNamespace("Rez"); funs = Filter(is.function, mget(getNamespaceExports("Rez"), ns))
    takes = names(funs)[vapply(funs, function(f) isTRUE(names(formals(args(f)))[1] %in% c("df",".data","data","x")), TRUE)]
    called = unlist(lapply(list(keep,renew,lose,same), function(calls) lapply(calls, all.names)))
    tested = c(called, other, "ez.labelvar", "ez.vi", "ez.describe", "ez.vx", "ez.scatterplots")
    # second names of a function
    second = Filter(function(n) any(vapply(funs[intersect(tested,names(funs))], identical, TRUE, funs[[n]])), takes)
    expect_equal(setdiff(takes, c(tested,second)), character())
})
