test_cases(list(
    labels_foreign = function() {
        x = structure(c(0,1,1), value.labels=c(boy=1,girl=0))
        d = data.frame(a=1:2, b=3:4); attr(d,"variable.labels") = c(a="A label", gone="deleted column")
        list(ez.getlabels(x), ez.2label(x), ez.2factor(x), ez.2value(x), ez.setlabels(x,NULL), ez.getlabel(d), lapply(ez.label.swap(d), attributes))
    },
    labels_text = function() {
        x = ez.setlabels(c("f","m","f"), c(Female="f",Male="m"))
        list(ez.2label(x), ez.2factor(x), ez.2value(x), ez.2value(ez.2factor(x)), ez.2value(c("2","4","6.3"),start.at=NULL), ez.2value(c("","2","1")))
    },
    labels_options = function() {
        x = ez.setlabel(ez.setlabels(c(1,2,3,2), c(low=1,mid=2)), "Level")
        list(ez.2label(x,prefix=TRUE), ez.2label(x,add.non.labelled=FALSE), ez.2factor(x,ref.lvl=2), ez.2value(data.frame(p=factor(c("x","y")),q=1:2)), ez.2label(data.frame(x),"x"))
    }
))

test_that("variable labels of a data frame", {
    d = data.frame(a=1:2, b=3:4)
    expect_equal(ez.getlabel(ez.setlabel(d, c("A","B"))), c(a="A",b="B")); s = ez.setlabel(d, c("Bee"="b")); expect_equal(ez.getlabel(s), c(a="",b="Bee")); expect_equal(ez.getlabel(s,"b"), c(b="Bee"))
    f = ez.label.swap(s,mode=1); expect_equal(attr(f,"variable.labels"), c(a="",b="Bee")); expect_null(attr(f$b,"label")); expect_equal(ez.label.swap(f,mode=2), s, ignore_attr=FALSE)
    expect_null(ez.getlabel(ez.label.swap(d))); expect_equal(ez.labels.get(data.frame(x=structure(1:2, value.labels=c(a=1)))), list(x=c("1"="a")))
})
