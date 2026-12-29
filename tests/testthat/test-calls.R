# Many ordinary calls, one line each. Their results and printed text are compared with golden/calls_*.txt,
# so that an upgrade that changes any of them is noticed. That the statistics are right is checked in test-verify.R.
set.seed(42); n = 60
d = data.frame(id=1:n, a=sample(c("x","y","z",NA),n,TRUE), f=factor(sample(c("lo","mid","hi",NA),n,TRUE),c("lo","mid","hi")), num=round(rnorm(n),2), k=sample(c(1:4,NA),n,TRUE), y=round(rexp(n)+.1,3), g=sample(0:1,n,TRUE), ch=sample(c("1","2","", "."),n,TRUE), stringsAsFactors=FALSE)
d$num[3] = 9; d$num[7] = NA
l = d; attr(l$g,"label") = "Group"; attr(l$g,"labels") = c(ctrl=0,pat=1); attr(l$f,"label") = "Level"; attr(l$num,"label") = "Number"
cars = cars2()

# list(value, printed text) of each call
calls = function(...) {
    code = as.list(substitute(list(...)))[-1]; env = list2env(list(d=d,l=l,cars=cars), parent=environment(ez.lms))
    function() lapply(unname(code), function(call) {
        out = printed(value <- suppressWarnings(on_device(eval(call,env))))
        list(if (inherits(value,"ggplot")) gg(value) else value, out)
    })
}

test_cases(list(
    calls_recode = calls(
        ez.recode(d,"a","'x'='A';'y'='B'"),
        ez.recode(d,"a","c('x','y')='A';else='Z'"),
        ez.recode(d,"f","'lo'='L';'hi'='H'"),
        ez.recode(d,"f","'lo':'mid'='L'"),
        ez.recode(d,"f","c('lo','hi')='ends';else='m'"),
        ez.recode(d,"k","1:2=0;3:4=1"),
        ez.recode(d,"k","1=9;NA=0"),
        ez.recode(d,"num","Lo:0=0;0:Hi=1"),
        ez.recode(d,"k","1->5;else->0",keep.old=TRUE),
        ez.replace(d,"a","x","XX"),
        ez.replace(d,"f","lo","low"),
        ez.replace(d,"k",1,99),
        ez.replace(d,NULL,1,99),
        ez.replacewhen(d,k=2,num=0,f="mid")
    ),
    calls_count = calls(
        ez.count(d),
        ez.count(d,"k"),
        ez.count(d$a,"x"),
        ez.countif(d["k"],".>2",na.rm=TRUE),
        ez.duplicated(d,"a"),
        ez.duplicated(d$k,value=TRUE),
        ez.duplicated(d$k,value=TRUE,keepall=FALSE),
        ez.duplicated(d,c("a","k"),keepall=FALSE),
        ez.duplicated(d,"k",vec=FALSE),
        ez.duplicated(d$k,keepall=FALSE),
        ez.duplicated(cbind(d,z=d$k),dim=2),
        ez.notduplicated(d$k),
        ez.notduplicated(d,"k")
    ),
    calls_rows = calls(
        ez.dropna(d),
        ez.dropna(d,"num"),
        ez.dropna(d[c("id","num","k")]),
        ez.colrm(d,"a"),
        ez.colrm(d,c("a","num")),
        ez.colvalues(d,c("a","ch")),
        ez.label.val(ez.label.var(l,""),""),
        ez.label.val(l$g,""),
        ez.label.copy(d,l)
    ),
    calls_factor = calls(
        ez.factorder(d,"f","za"),
        ez.factorder(d,"f","as"),
        ez.factorder(d,"a","num"),
        ez.factorder(d,"a","num:za"),
        ez.factorder(d,"f",c("hi","mid","lo")),
        ez.factorder(d$a,"za"),
        ez.factordrop(d[1:3,]),
        ez.factordrop(droplevels(d$f)),
        ez.factorname(d,"f",c("a","b","c"))
    ),
    calls_convert = calls(
        ez.2factor(l),
        ez.2factor(l,"g"),
        ez.2value(ez.2factor(l),"g"),
        ez.2value(l),
        ez.2label(l),
        ez.2label(l,"g"),
        ez.2char(l),
        ez.2char(l,"g")
    ),
    calls_basic = calls(
        ez.num(d),
        ez.num(d,"ch"),
        ez.num(d,"f",force=TRUE),
        ez.num(d["ch"],force=TRUE),
        ez.num(d$ch),
        ez.num(d$a),
        ez.str(d),
        ez.str(d,NA),
        ez.str(d,"k"),
        ez.trim(d),
        ez.trim("  a   b ",2),
        ez.trim(c("  a   b ",NA)),
        age_calc(as.Date("1981-03-31"),as.Date("2021-02-15"),"months"),
        ez.age(as.Date(c("1981-03-31","1996-02-29","1999-12-31",NA)),as.Date(rep("2021-02-15",4))),
        ez.age(as.Date(c("1981-03-31","1996-02-29","1999-12-31",NA)),as.Date(rep("2021-02-15",4)),"months"),
        ez.age(as.Date(c("1981-03-31","1996-02-29")),as.Date(rep("2021-02-15",2)),"days")
    ),
    calls_outlier = calls(
        ez.outlier(d$num),
        ez.outlier(d$num,method="mad",fillout="mean"),
        ez.outlier(d$num,method="iqr",cutoff=1.5,fillout="na",plot=TRUE),
        ez.outlier(d,"num",method="z",cutoff=2,fillout="na"),
        ez.outlier(d,c("num","y"),method="mad",fillout="median",plot=TRUE),
        ez.outlier(d,"num",method=c("z","mad","iqr"),cutoff=c(3,5,1.5),hack=TRUE,plot=TRUE)
    ),
    calls_scale = calls(
        ez.scale(d[c("num","y")]),
        ez.scale(d$num),
        ez.scale(d,c("num","y"),center=FALSE),
        ez.zresid(lm(mpg~wt,mtcars)),
        ez.zresidize(mtcars,"mpg","wt"),
        ez.zresidize(mtcars,c("mpg","hp"),c("wt","qsec"),model="rlm",scale=FALSE)
    ),
    calls_vi = calls(
        ez.vi(d$num),
        ez.vi(d$y),
        ez.vi(d$f),
        ez.vi(l$g),
        ez.vi(d$a),
        ez.vi(d),
        ez.vi(l,plot=FALSE)
    ),
    calls_boxcox = calls(
        ez.boxcox(d$y),
        ez.boxcox(d$y,precise="raw",method="modified.tukey"),
        ez.boxcox(d,c("num","y"),print2scr=TRUE),
        ez.boxcox(d$y,force=FALSE,plot=FALSE)
    ),
    calls_lms = calls(
        ez.lms(mtcars,"mpg","wt"),
        ez.lms(mtcars,"mpg~wt+hp",model="lm"),
        ez.lms(mtcars,c("mpg","hp"),c("wt","qsec","drat"),covar="disp",model="lm",plot=TRUE),
        ez.lms(mtcars,"mpg",c("wt","qsec"),plot=TRUE),
        ez.lms(cars,"mpg~wt|am",model="lm")
    ),
    calls_anova = calls(
        ez.anovas1b(cars,"mpg","cyl"),
        ez.anovas1b(cars,"mpg","cyl",covar="wt"),
        ez.anovas1b(cars,c("mpg","hp"),c("cyl","am"),plot=TRUE),
        ez.anovas1b(cars,"mpg~cyl+wt")
    ),
    calls_logistics = calls(
        ez.logistics(cars,"am","wt"),
        ez.logistics(cars,"am",c("wt","hp","qsec"),plot=TRUE),
        ez.logistics(cars,"am","qsec",covar="hp")
    ),
    calls_tables = calls(
        ez.fishers(cars,"am","cyl"),
        ez.fishers(cars,c("am","vs"),c("cyl","gear"),plot=TRUE),
        ez.table(cars,"cyl","am"),
        ez.table2(cars,"cyl","am"),
        dprime(10,3,2,15),
        dprime(c(10,12),c(3,1),c(2,5),c(15,9),adjusted=TRUE),
        fisher.posthoc(as.matrix(table(cars$cyl,cars$am)),cramer=TRUE),
        fisher.posthoc(as.matrix(table(cars$gear,cars$cyl)),compare="col",method="holm",gtest=FALSE)
    ),
    calls_plots = calls(
        ez.maxnp(airquality),
        ez.maxnp(airquality,"Temp","Wind"),
        ez.violinplot(cars,"mpg~cyl"),
        ez.scatterplots(iris,"Species"),
        ez.scatterplots(mtcars[1:4]),
        ez.scatterplots(mtcars[1:4],lm=TRUE,ci=TRUE),
        ez.scatterplots(mtcars[1:4],lm=TRUE,ellipses=TRUE,cor=FALSE),
        ez.scatterplots(mtcars[1:4],ci=TRUE,scale=FALSE,stars=FALSE),
        ez.scatterplots(mtcars[1:4],ellipses=TRUE,smooth=FALSE,density=FALSE,rug=FALSE),
        ez.scatterplots(mtcars[c(1,2,9)],smoother=TRUE,histogram=FALSE),
        ez.scatterplots(d[c("num","y","a")],cor.method="spearman"),
        ez.wherena(airquality),
        ez.wherena(mtcars)
    )
))
