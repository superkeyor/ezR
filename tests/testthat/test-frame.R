test_cases(list(
    # they pass their arguments on, including unevaluated ones
    wrappers = function() {a = 1:2; ez.import(tools); list(ez.frame(a, b=a*2), ez.rename(data.frame(x=1), c(x="y")), ez.split(iris, Species, .drop=FALSE) %>% dplyr::n_groups(),
        ez.sort(data.frame(a=1:3), dplyr::desc(a))$a, tryCatch(ez.error("x ", 1), error=function(e) list(conditionMessage(e), conditionCall(e))), ez.sd(c(1,NA,3), na.rm=TRUE), ez.exists("nope"), "package:tools" %in% ez.path())},
    len = function() list(ez.len("abc"), ez.len(c("a","b")), ez.len(data.frame(a=1:3)), ez.len(NA), ez.len(5)),
    long_wide = function() {
        w = data.frame(id=1:2, t_1=c(5,6), t_2=c(7,8))
        l = ez.2long(w, "id", "time", 1:2, "t", c("t_1","t_2"))
        wide = ez.2wide(l, "id", "time")
        attr(l,"reshapeLong") = NULL; attr(wide,"reshapeWide") = NULL
        list(l, wide)
    },
    labels = function() {df = labelled_df(); list(ez.getlabel(df$sex), ez.getlabels(df$sex), ez.2label(df$sex), ez.2factor(df$sex), ez.2value(factor(c("x","y","x"))), ez.2char(df$grp), ez.2label(df,"sex"), ez.label.get(df, names(df)))},
    label_swap = function() {df = labelled_df(); str = ez.labels.swap(df, mode=1); lapply(str, attributes)},
    factorder = function() {df = labelled_df(); list(levels(ez.factorder(df,"grp","za")$grp), levels(ez.factorder(df,"grp","score:za")$grp), levels(ez.factorder(df,"grp",c("c","a","b"))$grp), levels(ez.factorder(df$grp,"as")), levels(ez.factorlevel_safe(df$grp[1:2])))},
    factorname = function() printed(print(ez.factorname(factor(c("a","b","a")), c("X","Y")))),
    recode = function() {df = data.frame(a=c(1,5,9,NA), b=c("x","y","x","z")); list(ez.recode(df,"a","min thru 4=0; 5 thru max=1"), ez.recode(df,"b","'x'='1';else='2'"), ez.recode2(df,"a","5=50"), ez.recode(data.frame(f=factor(c("p","q"))),"f","'p'='r'"))},
    replace = function() {df = data.frame(a=c(1,2,NA), b=factor(c("x","y","x"))); list(printed(r <- ez.replace(df,"a",NA,0)), r, ez.replace(df,"b","x","w",print2scr=FALSE), ez.replace(df,2,9,print2scr=FALSE), printed(r2 <- ez.replacewhen(df,a=1,b="y")), r2)},
    count = function() {df = data.frame(a=c(1,NA,3), b=c(NA,NA,3)); list(ez.count(df), ez.count(df,3), ez.count(df,dim=1), ez.count(df,dim=2), ez.count(list(1,NA)), ez.count(df,NA,"b"), ez.count(factor(c("a",NA))))},
    countif = function() {df = data.frame(a=c(1,5,3), b=c(9,NA,3)); list(ez.countif(df, ".>2", na.rm=TRUE), ez.countif(df, ".>2 & .<6", dim=1, na.rm=TRUE), ez.countif(df, "is.na(.)", dim=2), ez.countif(c(1,2,3), ".>=2"), ez.countif(df, ".==3", col="a"))},
    cols = function() {df = data.frame(b=1,a=2,c=3); list(names(ez.recols(df,"az")), names(ez.recols(df,"za",c("a","b"))), names(ez.move(df,"c first; b last")), names(ez.move(df,"a before b")), names(ez.rncols(df,c("x","y","z"))), names(ez.rncol(df,c(a="A"))), names(ez.rename(df,c(a="A"))), names(ez.2lower(data.frame(AB=1))), ez.newcol(df,"n",5))},
    selcol = function() list(ez.selcol(iris), ez.selcol(iris,"Species"), ez.selcol(iris,1:2), ez.selcol(iris,"starts_with('Sepal')"), ez.selcol(iris,"Sepal.Width:Petal.Width"), ez.selcol(iris,"-Species"), ez.selcol(iris, c("Species","contains('Len')"))),
    duplicated = function() {df = data.frame(a=c(1,1,2,3,3), b=c("x","x","y","z","w")); list(ez.duplicated(df), ez.duplicated(df,"a",value=TRUE), ez.duplicated(c(1,2,1),vecgroup=TRUE), ez.duplicated(c("p","q","p","q"),vecgroup=TRUE), ez.notduplicated(df,value=TRUE), ez.duplicated(data.frame(p=1:2,q=1:2,r=3:4),dim=2))},
    verbs = function() list(ez.compute(data.frame(a=1:2), b=a*2), ez.select(iris, Sepal.Length>7.6)$Sepal.Length, ez.sort(data.frame(a=c(3,1)), a), ez.unique(data.frame(a=c(1,1))), nrow(dplyr::summarise(ez.split(iris,Species), n=dplyr::n()))),
    left_join = function() {out = printed(z <- ezR::left_join(data.frame(k=1:3,a=1:3), data.frame(k=2:3,b=2:3), by="k")); list(out,z)},
    del_dropna = function() {df = data.frame(a=1:3, b=NA, c=c("","",""), d=c(1,NA,3)); list(printed(r <- ez.del(df)), r, ez.del(df,0.9,print2scr=FALSE), ez.del(df,"a",print2scr=FALSE), ez.del(df,c("a","nope"),print2scr=FALSE), ez.dropna(df,"d",print2scr=FALSE), ez.dropna(df,n=1,print2scr=FALSE), ez.dropna(df,n=c(1,2),print2scr=FALSE), ez.dropna(c(1,NA,2)), ez.dropna(factor(c("a",NA))))},
    header_append = function() list(ez.header(a=character(),b=numeric()), dim(ez.header(col=c("x","y"))), ez.append(data.frame(a=1,b="x"), list(2,"y"), print2scr=FALSE), ez.ppq(1:3,c("a","b")), ez.coalesce(c(NA,3,3)), ez.coalesce(c(NA_character_,NA)), ez.transpose(list(1:2,3:4))),
    clean = function() list(names(ez.clcolnames(data.frame(`a b`=1,`_c`=2,check.names=FALSE))), names(ez.clcolnames(data.frame(`a b`=1,`c d`=2,check.names=FALSE),col=1)), ez.clcoldata(c("01a","b")), ez.clcoldata(data.frame(x=c("0a","b"),n=1:2)), attributes(ez.clattr(labelled_df())$sex)),
    attrs = function() {df = labelled_df(); a = ez.copyattr(df); b = ez.pasteattr(data.frame(sex=1:2,score=3:4,grp=5:6), a); list(a, attributes(b$sex))},
    match = function() {df = data.frame(k=c("b","a","c","a"),v=1:4); list(ez.match(df,"k",c("a","c")), ez.match2(df,"k",c("a","b")))}
))

test_that("size and names", {
    d = ez.play(); expect_equal(ez.size(d), c(4,6)); expect_equal(ez.size(d,1), 4); expect_equal(ez.size(d,2), 6)
    expect_equal(ez.rnames(d), c("a","b","c","d")); expect_equal(ez.cnames(d), names(d)); expect_equal(ez.names(d), names(d))
    expect_equal(ez.rnames(ez.reindex(d[3:4,])), c("1","2"))
})

test_that("ez.2char keeps the labels", {
    d = labelled_df(); d$grp = ez.setlabel(d$grp, "Group")
    expect_type(ez.2char(d)$grp, "character"); expect_equal(ez.getlabel(ez.2char(d)$grp), "Group"); expect_equal(ez.2char(d,"grp"), ez.2char(d)); expect_equal(ez.2char(1:2), 1:2)
})

test_that("ez.2factor with drop.na makes declared missing codes NA", {
    x = haven::labelled_spss(c(1,2,9), c(no=1,yes=2,refused=9), na_values=9)
    expect_equal(as.character(ez.2factor(x, drop.na=TRUE)), c("1","2",NA)); expect_equal(as.character(ez.2factor(x)), c("1","2","9"))
})

test_that("ez.factorder, every order, for a column and a vector", {
    x = c("b","c","a","b"); d = data.frame(x=x, n=c(3,1,2,3)); lv = function(...) levels(ez.factorder(...))
    expect_equal(lv(x,"as"), c("b","c","a")); expect_equal(lv(x,"az"), c("a","b","c")); expect_equal(lv(x,"za"), c("c","b","a")); expect_equal(lv(x,c("c","a","b")), c("c","a","b"))
    for (o in list("as","az","za",c("c","a","b"))) expect_equal(levels(ez.factorder(d,"x",o)$x), lv(x,o))
    expect_equal(levels(ez.factorder(d,"x","n")$x), c("c","a","b")); expect_equal(levels(ez.factorder(d,"x","n:az")$x), c("c","a","b")); expect_equal(levels(ez.factorder(d,"x","n:za")$x), c("b","a","c"))
    expect_error(ez.factorder(d,"nope","az"), "single exisiting"); expect_match(printed(ez.factorder(x,"az",print2scr=TRUE)), "converting", all=FALSE)
})

test_that("ez.factorname renames levels", {
    d = data.frame(x=c("a","b","a")); expect_equal(as.character(ez.factorname(d,"x",c("X","Y"))$x), c("X","Y","X")); expect_equal(as.character(ez.factorname(c("a","b"),c("X","Y"))), c("X","Y"))
    expect_match(printed(ez.factorname(d,"x",c("X","Y"),print2scr=TRUE)), "Renamed", all=FALSE); expect_error(ez.factorname(d,"nope",c("X","Y")), "single exisiting")
})

test_that("ez.recode: ranges, NA, else and factors", {
    d = data.frame(n=c(1,5,9,NA), s=c("a","b","c",NA), f=factor(c("lo","mid","hi",NA), c("lo","mid","hi")))
    expect_equal(ez.recode(d,"n","NA=0; 1 thru 5=1; else=2")$n, c(1,1,2,0)); expect_equal(ez.recode(d,"n","c(1,9)=7")$n, c(7,5,7,NA)); expect_equal(ez.recode(d,"s","'a'='z'; NA='none'")$s, c("z","b","c","none"))
    expect_equal(as.character(ez.recode(d,"f","'lo'='x'; 'mid'='x'")$f), c("x","x","hi",NA)); expect_equal(as.character(ez.recode(d,"f","'lo'='x'; else='y'")$f)[1:3], c("x","y","y"))
    expect_error(ez.recode(d,"nope","1=2"), "single exisiting")
    # signs and words in quotes are text, empty rules do not count, and a missing or wrong part is an error
    expect_equal(ez.recode(d,"s","'a'='lo; else=1:2';; 'b' -> 'x->y';")$s, c("lo; else=1:2","x->y","c",NA)); expect_equal(ez.recode(d,"n","MIN thru 5=0; Hi=1")$n, c(0,0,1,NA))
    expect_error(ez.recode(d,"n","1=2; 5"), "not a rule"); expect_error(ez.recode(d,"n","1=="), "cannot read the rules"); expect_error(ez.recode(d,"f","'lo':'nope'='x'"), "not a level of f: nope"); expect_error(ez.recode(d,"f","'hi':'lo'='x'"), "in the order lo, mid, hi")
    expect_warning(ez.recode(d,"s","'a':'b'='x'"), "alphabet"); expect_no_warning(ez.recode(data.frame(n=NA_real_),"n","1=2"))
})

test_that("ez.replace and ez.replacewhen", {
    d = data.frame(a=c(1,2,2), b=c("x","y","y"))
    out = printed(r <- ez.replace(d,2,5)); expect_equal(r$a, c(1,5,5)); expect_match(out, "2 values replaced", all=FALSE)
    out = printed(r <- ez.replace(data.frame(a=c(1,NA)),NA,5)); expect_equal(r$a, c(1,5)); expect_match(out, "1 values replaced", all=FALSE)
    out = printed(r <- ez.replacewhen(d,a=2,b=NA)); expect_equal(r$b, c("x",NA,NA)); expect_match(out, "2 row\\(s\\) replaced", all=FALSE)
    printed(r <- ez.replacewhen(d,a=2,b="z")); expect_equal(r$b, c("x","z","z")); printed(r <- ez.replacewhen(d,a=7,b="z")); expect_equal(r, d)
})

test_that("order and names of columns", {
    d = data.frame(b=1,a=2,c=3)
    expect_named(ez.recols(d,"za"), c("c","b","a")); expect_named(ez.recols(d,"az",c("b","c")), c("a","b","c")); expect_named(ez.recols(d,c("c","a","b")), c("c","a","b"))
    expect_error(ez.recols(d,"a"), "length"); expect_error(ez.recols(d,"a",c("a","b")), "length"); expect_error(ez.rncols(d,c("x","y")), "length")
    expect_named(ez.clcolnames(data.frame(a.b=1), ".", "_", fixed=TRUE), "a_b")
})

test_that("ez.notduplicated and ez.duplicated by row, column and as a data frame", {
    d = data.frame(a=c(1,1,2), b=c(1,1,2), c=c(4,5,6))
    expect_equal(ez.notduplicated(d,"a",value=TRUE), d[3,]); expect_named(ez.notduplicated(d,dim=2,value=TRUE), "c"); expect_equal(ez.notduplicated(c(1,1,2),value=TRUE), 2)
    expect_equal(ez.notduplicated(c(1,1,2),vec=FALSE), data.frame(NotDuplicated=c(FALSE,FALSE,TRUE))); expect_named(ez.duplicated(d,dim=2,value=TRUE), c("a","b"))
    expect_equal(ez.duplicated(c(1,1,2),vec=FALSE)$Duplicated, c(TRUE,TRUE,FALSE))
})

test_that("messages, clean-up and attributes", {
    d = data.frame(a=c(1,NA,3,4), b=1:4)
    expect_match(printed(ez.del(d,.9)), "1 cols removed", all=FALSE); expect_match(printed(ez.del(d,"a")), "1 columns deleted", all=FALSE); expect_match(printed(ez.dropna(d)), "1 rows containing NAs", all=FALSE)
    expect_match(printed(r <- ez.append(data.frame(a=1),list(2))), "2", all=FALSE); expect_equal(r$a, c(1,2))
    out = printed(r <- ez.coalesce(c(1,2,NA))); expect_equal(r, "1 | 2"); expect_match(out, "multiple unique", all=FALSE)
    expect_equal(ez.clcoldata(data.frame(x=c("0a","b"),y=c("0c","d")),"x"), data.frame(x=c("A","B"),y=c("0c","d")))
    expect_equal(ez.clcoldata("AB",procedures="tolower"), "ab"); expect_equal(ez.clcoldata(factor(c("a","b"))), factor(c("A","B")))
    l = labelled_df(); r = ez.clattr(l,"sex"); expect_null(ez.getlabels(r$sex)); expect_null(ez.getlabel(r$sex))
    p = ez.pasteattr(data.frame(sex=1:2,x=1:2), NULL, ez.copyattr(l)); expect_equal(ez.getlabel(p$sex), "Sex of person"); p = ez.pasteattr(data.frame(sex=1:2), "sex", ez.copyattr(l)); expect_equal(ez.getlabel(p$sex), "Sex of person")
    expect_error(ez.match(d,"nope",1), "single exisiting"); expect_error(ez.match2(d,"nope",1), "single exisiting")
    f = factor(c("a","b"))[1]; expect_match(printed(ez.factorelevel(f,print2scr=TRUE)), "resetting", all=FALSE); expect_equal(levels(ez.factorelevel(data.frame(f=f))$f), "a")
})
