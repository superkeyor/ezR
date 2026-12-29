test_cases(list(
    labels_foreign = function() {
        x = structure(c(0,1,1), value.labels=c(boy=1,girl=0))
        d = data.frame(a=1:2, b=3:4); attr(d,"variable.labels") = c(a="A label", gone="deleted column")
        list(ez.label.val(x), ez.2label(x), ez.2factor(x), ez.2value(x), ez.label.val(x,NULL), ez.label.var(d), lapply(ez.label.var(d,c("New"="b")), attributes))
    },
    labels_text = function() {
        x = ez.label.val(c("f","m","f"), c(Female="f",Male="m"))
        list(ez.2label(x), ez.2factor(x), ez.2value(x), ez.2value(ez.2factor(x)), ez.2value(c("2","4","6.3"),start.at=NULL), ez.2value(c("","2","1")))
    },
    labels_options = function() {
        x = ez.label.var(ez.label.val(c(1,2,3,2), c(low=1,mid=2)), "Level")
        list(ez.2label(x,prefix=TRUE), ez.2label(x,add.non.labelled=FALSE), ez.2factor(x,ref.lvl=2), ez.2value(data.frame(p=factor(c("x","y")),q=1:2)), ez.2label(data.frame(x),"x"))
    }
))

test_that("variable labels of a data frame", {
    d = data.frame(a=1:2, b=3:4)
    expect_equal(ez.label.var(ez.label.var(d, c("A","B"))), c(a="A",b="B")); s = ez.label.var(d, c("Bee"="b")); expect_equal(ez.label.var(s), c(a="",b="Bee")); expect_equal(ez.label.var(s["b"]), c(b="Bee"))
    expect_equal(ez.label.var(d, c(b="Bee")), s); expect_equal(ez.label.var(d, ez.label.var(s)), s); expect_null(ez.label.var(d)); expect_equal(ez.label.val(data.frame(x=structure(1:2, value.labels=c(a=1)))), list(x=c("1"="a")))
})

test_that("value labels are matched by code", {
    x = ez.label.var(ez.label.val(c(1,3,4,3), c(primary=1,secondary=2,college=3,graduate=4)), "Education"); right = c("primary","college","graduate","college")
    for (f in list(ez.2factor(x), ez.2factor(x,ref.lvl=3), ez.factorder(ez.2factor(x),"za"), ez.factorder(x,"as"), ez.2char(ez.2factor(x)), ez.2value(ez.2factor(x))))
        {expect_equal(as.character(ez.2label(f)), right); expect_equal(ez.label.var(ez.2label(f)), "Education")}
    expect_equal(levels(ez.2label(ez.2factor(x))), names(attr(x,"labels"))); expect_equal(levels(ez.2label(ez.2factor(x,ref.lvl=3)))[1:3], c("college","primary","graduate"))
    expect_equal(ezR:::.freqtable(ez.2factor(x))$text, c("1[primary]","3[college]","4[graduate]"))
    expect_equal(as.vector(ez.2value(ez.2factor(x))), c(1,3,4,3)); expect_equal(attr(ez.2value(ez.2factor(x),start.at=0),"labels"), c(primary=0,college=2,graduate=3))
    # text such as 01 stays as it is
    y = ez.2factor(ez.label.val(c("01","02"), c(one="01",two="02"))); expect_equal(levels(y), c("01","02")); expect_equal(as.character(ez.2label(y)), c("one","two"))
    # codes without a label
    z = ez.label.val(c(1,2), c(low=1)); expect_equal(as.character(ez.2label(z)), c("low","2")); expect_equal(as.character(ez.2label(z,add.non.labelled=FALSE)), c("low",NA))
    expect_equal(as.character(ez.2label(ez.2factor(z,add.non.labelled=FALSE),add.non.labelled=FALSE)), c("low",NA))
})

test_that("user-defined missing values keep their label, or become NA with drop.na", {
    x = haven::labelled_spss(c(1,2,9), c(no=1,yes=2,refused=9), na_values=9)
    expect_equal(as.character(ez.2label(x)), c("no","yes","refused")); expect_equal(as.character(ez.2label(x,drop.na=TRUE)), c("no","yes",NA))
})

test_that("ez.label.copy puts lost labels back", {
    d = data.frame(a=c(1,2,2), b=c("f","m","f"), n=1:3); d$a = ez.label.var(ez.label.val(d$a,c(yes=1,no=2)),"A"); d$b = ez.label.val(d$b,c(Female="f",Male="m")); d$f = ez.2factor(d$a)
    for (lost in list(d[1:2,], subset(d,n<3), rbind(d,d), merge(d,d["n"]))) {
        expect_null(ez.label.val(lost)$f); r = ez.label.copy(lost,d)
        expect_equal(ez.label.var(r), ez.label.var(d)[names(r)]); expect_equal(ez.label.val(r), ez.label.val(d)[names(r)]); expect_equal(ez.2label(r)$a, ez.2label(r)$f)
    }
    # columns that are only in one of them, and labels that the source does not have
    r = ez.label.copy(data.frame(a=1,new=ez.label.var(5,"New")), d); expect_equal(ez.label.var(r), c(a="A",new="New")); expect_equal(ez.label.var(ez.label.copy(ez.label.var(d["n"],"N"),d)), c(n="N"))
    # a single variable, also as another type
    expect_equal(ez.label.val(ez.label.copy(c("1","2"),d$a)), c("1"="yes","2"="no")); expect_equal(ez.label.val(ez.label.copy(2:3,d$f)), c("1"="yes","2"="no")); expect_error(ez.label.copy(d,d$a), "both be data frames")
})

test_that("variable labels of the foreign package can be changed and removed", {
    d = data.frame(a=1:2, b=3:4); attr(d,"variable.labels") = c(a="A old", b="B old")
    expect_equal(ez.label.var(ez.label.var(d,c("A new"="a"))), c(a="A new",b="B old")); expect_equal(ez.label.var(ez.label.var(d,c("A new","B new"))), c(a="A new",b="B new"))
    for (none in list("",NULL)) {expect_null(ez.label.var(ez.label.var(d,none))); expect_null(ez.label.var(ez.label.var(ez.label.copy(d,d),none))); expect_null(ez.label.var(ez.label.var(ez.label.copy(d,d)$a,none)))}
    expect_equal(ez.label.var(ez.label.copy(data.frame(b=1),d)), c(b="B old")); expect_error(ez.label.var(d$a,c("A","B")), "only one variable label")
    # value labels in this style, and all of them after ez.saves
    d$b = structure(c(1,2), value.labels=c(no=2,yes=1)); expect_equal(ez.label.val(d), list(a=NULL,b=c("1"="yes","2"="no")))
    f = tempfile(fileext=".sav"); on.exit(unlink(f)); ez.saves(d,f); r = ez.reads(f); expect_equal(ez.label.var(r), c(a="A old",b="B old")); expect_equal(ez.label.val(r$b), c("1"="yes","2"="no"))
    expect_error(ez.label.var(d,c("X"="nocol")), "no such column: nocol"); expect_error(ez.label.var(d,c("A","B","C")), "3 labels for 2 columns")
})

test_that("all ways to give value labels", {
    v = function(x, ...) attr(suppressMessages(ez.label.val(x, ...)), "labels")
    expect_equal(v(c(2,1),c("1"="a","2"="b")), c(a=1,b=2)); expect_equal(v(c("1","2"),c(a=1)), c(a="1")); expect_null(v(ez.label.val(1:2,c(a=1)),"")); expect_null(v(ez.label.val(1:2,c(a=1)),NULL))
    # what ez.label.val returns can be set again
    for (x in list(ez.label.val(c(1,2),c(a=1,b=2,c=9)), ez.label.val(c("f","m"),c(a="f",b="m")), ez.label.val(factor(c("01","02")),c(a="01",b="02")))) expect_equal(ez.label.val(ez.label.val(x,""),ez.label.val(x)), x)
    # without values: one for each value
    expect_equal(v(c(5,1),c("a","b")), c(a=1,b=5)); expect_equal(v(c("m","f"),c("a","b")), c(a="f",b="m")); expect_error(v(c(1,3),c("a","b","c")), "3 labels for the 2 values 1, 3")
    o = factor(c("lo","hi"),c("lo","mid","hi")); expect_equal(v(o,c("L","H")), c(H="hi",L="lo"))
    expect_error(v(c("m","f"),c("a","b","c")), "3 labels for the 2 values"); expect_error(v(1:2,list(a=1)), "must be a vector")
    expect_null(ez.label.val(factor("a"))); d = ez.label.val(data.frame(p=1:2,q=2:1), c(no=1,yes=2)); expect_equal(ez.label.val(d), list(p=c("1"="no","2"="yes"),q=c("1"="no","2"="yes"))); expect_equal(ez.label.val(ez.label.val(d,"")), list(p=NULL,q=NULL))
})

test_that("ez.2na keeps an order of levels that is not the alphabet", {
    expect_equal(levels(ez.2na(factor(c("mid ","low"),c("low","mid ","high")))), c("low","mid")); expect_equal(levels(ez.2na(factor(c("2","10",""),c("2","10",""))))[1:2], c("2","10"))
    expect_equal(levels(ez.2na(factor(c(" b","a")))), c("a","b"))
})

test_that("ez.trim keeps the order of levels and the labels", {
    f = factor(c("low ","mid","high"), c("low ","mid","high")); expect_equal(levels(ez.trim(data.frame(f))$f), c("low","mid","high")); expect_equal(as.character(ez.trim(data.frame(f))$f), c("low","mid","high"))
    expect_equal(levels(ez.trim(data.frame(f=f[2:3]))$f), c("mid","high")); expect_equal(levels(ez.trim(data.frame(f=factor(c(" b","a"))))$f), c("a","b")); expect_equal(ez.trim(data.frame(f=factor("a",c("b","a"),ordered=TRUE)))$f, factor("a",ordered=TRUE))
    # the codes of the labels are trimmed with the values
    for (x in list(c("f ","m"), factor(c("f ","m")))) {r = ez.trim(data.frame(x=I(ez.label.val(x,c(Fem="f ",Mal="m")))))$x; expect_equal(as.character(ez.2label(r)), c("Fem","Mal"))}
})

test_that("ez.2long and ez.2wide keep the labels, also of factors", {
    v = function(x, name, labs=c(bad=1,good=2)) ez.label.var(ez.label.val(x,labs), name)
    d = data.frame(id=1:3, sex=v(c(1,2,2),"Sex",c(male=1,female=2)), z_1=c(5,6,7), z_2=c(8,9,7), m_1=v(c(1,2,1),"Mood"), m_2=v(c(2,2,1),"Mood after"))
    for (data in list(d, ez.2factor(d,c("sex","m_1","m_2")))) for (measure in list(c("z","m"), c("m","z"))) {
        r = ez.2long(data,"id","time",measure,print2scr=FALSE)
        expect_equal(as.character(ez.2label(r$m)), c("bad","good","bad","good","good","bad")); expect_equal(ez.label.var(r$m), "Mood"); expect_null(ez.label.var(r$z)); expect_equal(as.character(ez.2label(r$sex)), rep(c("male","female","female"),2)); expect_equal(ez.label.var(r$sex), "Sex")
        w = ez.2wide(r,"id","time",measure); expect_equal(as.character(ez.2label(w$m_2)), c("good","good","bad")); expect_equal(ez.label.var(w)[c("sex","m_1","m_2")], c(sex="Sex",m_1="Mood",m_2="Mood"))
    }
    # labels of a code that only one column has are added, contradicting ones are removed
    d$m_2 = v(c(3,2,1),"x",c(good=2,great=3)); expect_equal(ez.label.val(ez.2long(d,"id","time","m",print2scr=FALSE)$m), c("1"="bad","2"="good","3"="great"))
    d$m_2 = v(c(2,2,1),"x",c(good=1,bad=2)); out = printed(r <- ez.2long(d,"id","time","m")); expect_match(out, "value labels are removed", all=FALSE); expect_null(ez.label.val(r$m)); expect_equal(as.vector(r$m), c(1,2,1,2,2,1))
})

test_that("ez.2value keeps codes, and counts words from 0", {
    v = function(...) as.vector(ez.2value(...))
    expect_equal(v(factor(c(1,2,4))), c(1,2,4)); expect_equal(v(c("3","10")), c(3,10)); expect_equal(v(factor(c("m","f"))), c(1,0)); expect_equal(v(c(TRUE,FALSE)), c(1,0))
    expect_equal(v(factor(c(1,2,4)),start.at=0), c(0,1,3)); expect_equal(v(factor(c("m","f")),start.at=1), c(2,1)); expect_equal(v(data.frame(a=factor(5:6)),"a")[[1]][1:2], c(5,6), ignore_attr=TRUE)
})

test_that("functions that select rows or change a variable keep the labels", {
    d = data.frame(id=1:5, sex=ez.2factor(ez.label.val(c(1,2,2,1,2),c(male=1,female=2))), age=c(20,31,45,28,60)); d = ez.label.var(d, c("Sex"="sex","Age in years"="age"))
    for (r in list(ez.match(d,"id",c(3,1)), ez.match(d,"id",c(3,9),nomatch=NA), ez.match(d,"id",c(3,1),all=TRUE), ez.select(d,age>25))) {expect_equal(ez.label.var(r), ez.label.var(d)); expect_equal(ez.label.val(r), ez.label.val(d))}
    expect_equal(as.character(ez.2label(ez.match(d,"id",c(3,1)))$sex), c("female","male"))
    r = ez.zresidize(d,"age","id"); expect_equal(ez.label.var(r), ez.label.var(d)); expect_equal(ez.label.val(r), ez.label.val(d))
    # residuals are not codes any more
    d$age = ez.label.val(d$age, c(young=20)); expect_null(ez.label.val(ez.zresidize(d,"age","id")$age))
})
