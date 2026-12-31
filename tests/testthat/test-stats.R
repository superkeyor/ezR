test_cases(list(
    p_apa = function() p_apa_grid(FALSE),
    p_apa_exact = function() p_apa_grid(TRUE),
    round2 = function() round2(c(.055,-.055,1.005,2.5),2),
    compare = function() printed(ez.compare(1:3, 2:5, value=TRUE)),
    vx = function() {r = ez.vx(labelled_df(), debug=FALSE, path=tempfile(fileext=".xlsx")); list(r$row, r$col)},
    vv = function() lapply(list(ez.vv(1:3), ez.vv(c("b","a"),order="az"), ez.vc(c("a","b")), ez.vv(1:100,printn=2)), as.character),
    vi = function() list(printed(ez.vi(labelled_df())), printed(ez.vi(c(1,2,2,NA),plot=FALSE)), printed(ez.vi(labelled_df()$sex,plot=FALSE)), printed(ez.vi(list(a=1,b="x"))), printed(on_device(ez.vi(mtcars$mpg)))),
    describe = function() length(printed(ez.describe(mtcars))) > 20,
    outlier = function() {x = c(1:20,200); d = data.frame(x=x,y=rev(x)); list(ez.outlier(x,print2scr=FALSE), ez.outlier(x,method="mad",fillout="mean",print2scr=FALSE), ez.outlier(x,method="iqr",fillout="na",print2scr=FALSE), ez.outlier(d,"x",print2scr=FALSE), printed(ez.outlier(d,c("x","y"),method="iqr")), printed(on_device(ez.outlier(x,plot=TRUE))))},
    scale = function() list(ez.scale(1:5), ez.scale(data.frame(a=1:3,b=c("x","y","z")),"a"), ez.se(c(1,2,3,NA)), ez.r(mtcars[1:4]), ez.zresid(lm(mpg~wt,mtcars))[1:3], ez.zresidize(mtcars,"mpg",c("wt","hp"))$mpg[1:5]),
    zresidize_robust = function() lapply(c("lmrob","lmRob","rlm"), function(m) ez.zresidize(mtcars,"mpg","wt",model=m)$mpg[1:5]),
    anova1 = function() list(printed(r <- ez.anovas1b(cars2(),"mpg~cyl",reportF=TRUE)), r),
    anova_covar = function() list(printed(r <- ez.anovas1b(cars2(),"mpg~cyl+wt")), r),
    anova_many = function() on_device(ez.anovas1b(cars2(),c("mpg","hp"),c("cyl","gear"),report=FALSE,plot=TRUE)),
    lms = function() list(printed(r <- ez.lms(mtcars,"mpg~wt+hp",model=c("lm","rlm","lmrob"))), r),
    lms_lmRob = function() ez.lms(mtcars,"mpg","wt",model="lmRob",report=FALSE),
    lms_many = function() on_device(list(ez.lms(mtcars,c("mpg","qsec"),c("wt","hp"),model="lm",report=FALSE,plot=TRUE), ez.lms(mtcars,"mpg",c("wt","hp"),model="lm",report=FALSE,plot=TRUE))),
    lms_by = function() ez.lms(cars2(),"mpg~wt|am",model="lm",report=FALSE),
    logistics = function() on_device(list(printed(r <- ez.logistics(mtcars,"am",c("mpg","qsec"),covar="hp",plot=TRUE)), r, ez.logistics(mtcars,c("am","vs"),c("mpg","qsec"),report=FALSE,plot=TRUE))),
    fishers = function() on_device(list(printed(r <- ez.fishers(cars2(),"am",c("cyl","gear"),plot=TRUE)), r, ez.fishers(cars2(),c("am","cyl"),"gear",report=FALSE,plot=TRUE), ez.fishers(cars2(),c("am","cyl"),c("gear","vs"),report=FALSE,plot=TRUE))),
    posthoc = function() Rez:::fisher.posthoc(table(mtcars$cyl,mtcars$gear), gtest=TRUE),
    tables = function() list(printed(ez.table(cars2(),"cyl","am")), printed(ez.table(mtcars$cyl,mtcars$am)), printed(ez.table2(mtcars,cyl,am,dnn=c("cyl","am"))), printed(ez.table2(mtcars$cyl,mtcars$am))),
    maxnp = function() {d = airquality; on_device(ez.maxnp(d,"Temp",text.size=8))},
    dprime = function() list(ez.dprime(10,3,5,12), ez.dprime(c(10,8),c(3,4),c(5,7),c(12,11)), ez.dprime(10,3,5,12,adjusted=FALSE)),
    effect_size = function() list(printed(r1 <- ez.esd(m1=10,s1=2,n1=20,m2=8,s2=2.5,n2=22)), r1, printed(r2 <- ez.esd(t=2.1,n1=20,n2=22)), r2, printed(r3 <- ez.esd(t=2.1,n=20,r=.5)), r3, printed(r4 <- ez.esd(m12=1,s12=2,r=.5)), r4, printed(r5 <- ez.esd(m1=10,s1=2,m2=9,s2=2.2,r=.6)), r5),
    boxcox = function() list(printed(r <- on_device(ez.boxcox(mtcars$mpg))), r, printed(r2 <- ez.boxcox(c(-1,mtcars$mpg),plot=FALSE)), signif(r2,3), ez.boxcox(mtcars$hp,plot=FALSE,print2scr=FALSE,method="modified.tukey",precise="raw")),
    corrmatrix = function() ez.corrmatrix(mtcars[1:4], path=NULL)
))

test_that("setdiff2 is what only the second has", expect_equal(setdiff2(data.frame(a=1:2), data.frame(a=2:4))$a, 3:4))

test_that("ez.vx opens only the data, or also an overview", {
    data = NULL; local_mocked_bindings(ez.open=function(f) data <<- openxlsx::read.xlsx(f), ez.sleep=function(...) NULL)
    ez.vx(labelled_df(), debug=TRUE, overview=FALSE); expect_equal(data$sex, c("male","female","female","male",NA)); expect_equal(data$score, c(10.5,20,30,40,50))
    data = NULL; ez.vx(labelled_df(), debug=FALSE, overview=FALSE); expect_null(data)
    f = tempfile(fileext=".xlsx"); on.exit(unlink(f)); sheets = function(...) {r = ez.vx(labelled_df(), path=f, ...); expect_equal(names(r), c(openxlsx::getSheetNames(f),"pth")); r}
    expect_named(sheets(), c("row","col","dat","pth")); expect_equal(sheets()$dat, labelled_df()); expect_named(sheets(overview=FALSE), c("dat","pth")); expect_equal(sheets(overview=FALSE, label=FALSE)$dat, labelled_df())
})

titles_xml = function(titles) {x = tempfile(fileext=".xml"); writeLines(c("<r>",sprintf("<title>%s</title>",titles),"</r>"), x); x}

test_that("ez.citen looks up each title and saves the citations", {
    x = titles_xml(c("First paper","Second: paper","Similar","Unknown","")); f = tempfile(fileext=".xlsx"); on.exit(unlink(c(x,f)))
    article = function(title) list(sortpubdate="2020", pmcrefcount="", sortfirstauthor="A", lastauthor=list(), fulljournalname="J", title=title)
    pubmed = list("1"=article("First &lt;i&gt;paper&lt;/i&gt;."), "2"=article("[Second paper]."), "3"=article("Not the first paper"))
    local_mocked_bindings(entrez_search=function(db, term, ...) list(ids=switch(term, "First paper[Title]"=c("3","1"), "Second paper[Title]"="2", "Similar[Title]"="3", list())),
        entrez_summary=function(db, id, ...) pubmed[id],
        entrez_link=function(id, ...) list(links=list(pubmed_pubmed_citedin=if (id=="2") 1:20)), .package="rentrez")
    printed(r <- ez.citen(x, f))
    expect_equal(r$OriginalTitle, c("Second: paper","First paper","Similar","Unknown","")); expect_equal(r$pmcrefcount, c(20,0,NA,NA,NA)); expect_equal(r$TitleMatch, c(1,1,0,0,0))
    expect_equal(r$title[3:4], c("Not the first paper","")); expect_equal(r$ID, c(2,1,3,4,5)); expect_equal(openxlsx::read.xlsx(f)$pmcrefcount, r$pmcrefcount)
    printed(r <- ez.citen(x, f, index=1)); expect_equal(r$OriginalTitle, "First paper"); expect_error(ez.citen(x, f, index=0), "no titles")
})

test_that("ez.citen finds the right articles in the real pubmed", {
    tryCatch(rentrez::entrez_dbs(), error=function(e) skip(paste("pubmed cannot be reached:", conditionMessage(e))))
    # at least the citations of 2026-12
    known = c("The Hallmarks of Cancer"=11265, "Loss of recent memory after bilateral hippocampal lesions"=1849, "Highly accurate protein structure prediction with AlphaFold"=24495,
        "Dissociating normal aging from Alzheimer's disease: a view from cognitive neuroscience"=80, "zzqx blorptastic frumious quuxology"=NA)
    x = titles_xml(names(known)); f = tempfile(fileext=".xlsx"); on.exit(unlink(c(x,f)))
    printed(r <- ez.citen(x, f)); r = r[order(r$ID),]
    expect_equal(r$TitleMatch, c(1,1,1,1,0)); expect_equal(r$sortfirstauthor, c("Hanahan D","SCOVILLE WB","Jumper J","Toepper M","")); expect_equal(substr(r$sortpubdate,1,4), c("2000","1957","2021","2017",""))
    # a few citations may be withdrawn
    expect_true(all(r$pmcrefcount[1:4] > .9*known[1:4])); expect_true(is.na(r$pmcrefcount[5]))
})

test_that("p values as text", {
    expect_equal(unname(ez.p(c(.00001,.0004,.0123,.5),"p")), c("p < .0001","p < .001","p = .012","p = .500")); expect_match(ez.p(.04), "^\\.040$")
})

test_that("ez.outlier removes or replaces outliers, every method", {
    x = c(1:20,200)
    for (m in c("z","mad","iqr")) {
        printed(a <- ez.outlier(x,method=m)); expect_equal(a, 1:20); printed(b <- ez.outlier(x,method=m,fillout="na")); expect_equal(b, c(1:20,NA)); printed(k <- ez.outlier(x,method=m,fillout="median")); expect_equal(k, c(1:20,11))
        printed(n <- ez.outlier(c(1:20,NA),method=m)); expect_equal(n, c(1:20,NA))
    }
    printed(r <- ez.outlier(data.frame(x=x,y=1:21),"x")); expect_equal(r$y, 1:20); expect_match(printed(ez.outlier(x,method=c("z","iqr"),cutoff=c(3,1.5),hack=TRUE)), "Hack done", all=FALSE)
})

test_that("scaling and residuals, other methods", {
    m = lm(mpg~wt,mtcars); expect_equal(ez.zresid(m,"raw"), resid(m)); expect_equal(ez.zresid(m,"standard"), rstandard(m)); expect_error(ez.scale("a"), "numeric"); expect_equal(ez.z(1:3), c(-1,0,1))
    d = mtcars[1:3]; d$mpg[1] = NA; printed(r <- ez.r(d)); expect_equal(r["mpg","cyl"], cor(d$mpg,d$cyl,use="pairwise")); expect_equal(ez.r(mtcars,c("mpg","wt"),"spearman")[1,2], cor(mtcars$mpg,mtcars$wt,method="spearman"))
    d$wt = mtcars$wt; d$wt[2] = NA; expect_match(printed(ez.zresidize(d,"mpg","wt")), "1 cases of column mpg lost", all=FALSE)
})

test_that("ez.boxcox is the transformation of car", {
    y = mtcars$hp; l = car::powerTransform(y)$lambda[[1]]
    printed(r <- ez.boxcox(y,plot=FALSE,precise="raw")); expect_equal(as.vector(r), as.vector(car::bcPower(y,l)), tolerance=1e-5)
    z = 1/mtcars$mpg^2; printed(r <- ez.boxcox(z,plot=FALSE,method="modified.tukey",precise="raw")); expect_gt(cor(r,z,method="spearman"), .999)
    printed(r <- ez.boxcox(exp(-mtcars$wt)^-1,plot=FALSE,method="modified.tukey",precise="raw")); expect_length(r, 32)
    expect_match(printed(r <- ez.boxcox(c(NA,mtcars$qsec),na.rm=TRUE,force=FALSE,plot=FALSE)), "No transformation|lambda", all=FALSE); expect_error(ez.boxcox("a"), "numeric")
    printed(r <- ez.boxcox(mtcars,"hp",plot=FALSE)); expect_equal(r$mpg, mtcars$mpg); expect_false(identical(r$hp, mtcars$hp)); expect_match(printed(ez.boxcox(c(0,y),plot=FALSE,method="modified.tukey")), "switching", all=FALSE)
})

test_that("a test that cannot be computed gives NA and says so", {
    d = data.frame(y=c(1,2,3,4), k=1, g=factor("a"), b=c(0,1,0,1))
    out = printed(r <- ez.anovas1b(d,"y","g")); expect_true(is.na(r$p)); expect_match(out, "EZ Error", all=FALSE); out = printed(r <- ez.fishers(d,"b","g")); expect_true(is.na(r$p)); expect_match(out, "EZ Error", all=FALSE)
    for (f in list(ez.lms, ez.logistics)) {out = printed(r <- f(d,"b","k")); expect_true(is.null(r) || all(is.na(r$p)))}
})

test_that("ez.table2, Cramer's V and columns as groups", {
    r = Rez:::fisher.posthoc(table(mtcars$cyl,mtcars$am),compare="col",cramer=TRUE); t = table(mtcars$cyl,mtcars$am)
    expect_equal(r$p.Fisher, signif(fisher.test(t)$p.value,3)); expect_equal(r$Cramer.V, signif(sqrt(suppressWarnings(chisq.test(t,correct=FALSE))$statistic[[1]]/32),3))
    d = mtcars; printed(r <- ez.table2(d,cyl,am)); expect_equal(sum(r), 32); expect_equal(names(c(attr(r,"row.vars"),attr(r,"col.vars"))), c("cyl","am"))
})

test_that("ez.vv, ez.vi, ez.compare and ez.vx, other input", {
    expect_equal(as.character(ez.vv(c(2,3,1),order="za")), "3, 2, 1"); expect_match(as.character(ez.vv(letters,printn=2)), "'a', ?'b',\\.+,'y', ?'z'"); expect_match(printed(ez.vv(1:3,print2scr=TRUE)), "Total elements: 3", all=FALSE)
    d = data.frame(a=1:3); expect_match(printed(ez.compare(d,data.frame(a=2:5))), "Union: +5", all=FALSE)
    expect_match(printed(ez.vi(as.Date("2026-01-01")+0:2,plot=FALSE)), "2026-01-01", all=FALSE); expect_match(printed(ez.vi(as.matrix(d))), "a", all=FALSE); expect_match(printed(ez.vi(c(x=1),plot=FALSE)), "Named", all=FALSE)
    dup = data.frame(a=1,a=2,check.names=FALSE); expect_error(ez.vi(dup), "Duplicated"); expect_error(ez.vx(dup,path=tempfile(fileext=".xlsx")), "Duplicated"); expect_null(ez.vx(d,debug=FALSE))
    seen = NULL; local_mocked_bindings(ez.open=function(f) seen <<- openxlsx::getSheetNames(f), ez.sleep=function(...) NULL); ez.vx(data.frame(id=1:3,when=as.Date("2026-01-01")+0:2),id="id",debug=TRUE); expect_gt(length(seen), 0)
    f = tempfile(fileext=".xlsx"); on.exit(unlink(f)); ez.corrmatrix(mtcars[1:3],f); expect_equal(openxlsx::read.xlsx(f)[2,2], "-.85***")
    r = on_device(ez.maxnp(airquality,fixed="Wind")); expect_no_error(r)
})

test_that("ez.cohend is the same as ez.esd", {
    printed(a <- ez.cohend(t=2.5,n1=20,n2=20)); printed(b <- ez.esd(t=2.5,n1=20,n2=20)); expect_equal(a, b); expect_error(ez.cohend(), "from nothing")
})

test_that("ez.r prints which columns have NAs, and leaves the workspace alone", {
    d = data.frame(a=c(1,2,3,5,4,7), "b 1"=c(2,1,4,3,6,5), same=1, check.names=FALSE); before = ls(globalenv(), all.names=TRUE)
    out = printed(r <- ez.r(d)); n = rowSums(is.na(r)); expect_gt(sum(n), 0)
    expect_match(out, sprintf("%s NAs contained", sum(n)), all=FALSE); for (v in names(n)[n>0]) expect_match(out, sprintf("^ *%s +%s$", v, n[[v]]), all=FALSE)
    expect_equal(ls(globalenv(), all.names=TRUE), before); expect_equal(printed(q <- ez.r(d,print2scr=FALSE)), character()); expect_equal(q, r); expect_equal(printed(ez.r(d[1:2])->q), character())
})
