test_cases(list(
    not_in = function() c("a","z") %!in% letters[1:3],
    quoted_flipflop = function() list(ez.quoted(c("a","b")), ez.flipflop(c(a="x",b="y"))),
    is_empty = function() list(is.empty(NULL), is.empty(""), is.empty("  "), unname(is.empty(c("a","",NA))), is.empty(FALSE), is.empty(3)),
    numeric_like = function() is.numericlike(c("1","-2.5","1e5","abc","","3L")),
    num = function() list(ez.num(c("1","2","")), ez.num(c("1","b")), ez.num(c("1","b"), force=TRUE, print2scr=FALSE), ez.num(factor(c("3","7")), force=TRUE), ez.num(data.frame(a=c("1","2"),b=c("x","y")))),
    dates = function() list(ez.date(c(42000,42001)), ez.date("01/31/2020"), ez.date(13500000000, origin="SPSS"), ez.date(737000, origin="MATLAB"), is.datelike(c("01/31/2020","x"))),
    times = function() list(ez.time(3600), ez.time("13:30"), ez.time(0.5, origin="Excel"), as.numeric(ez.time(3600, out.type="times"))),
    strings = function() list(ez.str(1:2), ez.strrev("abc"), ez.strcomp("A b.","ab"), ez.trim("  a   b "), ez.strreplace("a.a",".","-"), ez.regexprep("aBa","b","-"), ez.regexprepi("aBa","b","-"), ez.regexp("a1b22","[0-9]+"), ez.regexp("a1b22","[0-9]+",split=TRUE)),
    str_df = function() list(ez.str(data.frame(a=1:2,b=c(1.5,NA))), ez.str(data.frame(a=c(1,NA)), NA)),
    math = function() list(ez.quotient(7,2), ez.remainder(7,2), ez.range(1,5,2), ez.linspace(0,1,3), ez.repmat(1:2,2), ez.reshape(1:6,2,3), ez.arrayfun(function(a,b) a+b, matrix(1:4,2), matrix(1:4,2)), ez.find(c(0,1,2))),
    age = function() list(ez.age(as.Date(c("1980-02-29",NA,"2000-01-01")), as.Date(rep("2020-06-15",3))), ez.age(as.Date("2000-01-31"), as.Date("2020-06-15"), units="months"), as.numeric(ez.age(as.Date("2000-01-31"), as.Date("2020-06-15"), units="days"))),
    nan_blank = function() list(ez.2na(c(1,NaN,Inf)), ez.2na(c("a",""," . ","NA")), ez.2na(factor(c("a","","b"))))
))

test_that("short names of R functions", {
    expect_equal(not(TRUE), FALSE); expect_equal(and(TRUE,FALSE), FALSE); expect_equal(or(TRUE,FALSE), TRUE)
    x = c(-1.5, 2.46)
    expect_equal(ez.ceil(x), c(-1,3)); expect_equal(ez.floor(x), c(-2,2)); expect_equal(ez.fix(x), c(-1,2)); expect_equal(ez.round(x,1), c(-1.5,2.5))
    expect_equal(ez.typeof(1:2), "integer"); expect_true(is.date(Sys.Date())); expect_false(is.date("2026-01-01"))
    expect_equal(ez.join("-", "a", 1), "a-1"); expect_gte(system.time(ez.sleep(.1))[["elapsed"]], .09)
    r = ez.rand(50, 2, 3); expect_length(r, 50); expect_true(all(r >= 2 & r <= 3))
    expect_equal(ez.moment("%Y"), format(Sys.time(), "%Y")); expect_match(ez.moment(), "^\\d{4}-\\d\\d-\\d\\d_\\d\\d-\\d\\d-\\d\\d$")
})

test_that("ez.regexpi ignores case, ez.regexp does not", {
    expect_equal(ez.regexpi("aBcb","b"), list(start=c(2,4), end=c(2,4), match=c("B","b"), split=NULL), ignore_attr=TRUE)
    expect_equal(ez.regexp("aBcb","b")$match, "b"); expect_equal(ez.regexpi("aBcb","b",split=TRUE)$split, c("a","c"))
    expect_null(ez.regexpi("abc","x")$match); expect_equal(ez.regexpi("aBcb","b",once=TRUE)$match, "B")
})

test_that("ez.print writes to the screen and a file", {
    f = tempfile(); on.exit(unlink(f))
    expect_equal(printed({ez.print("one", f); ez.print("two", f)}), c("one","two")); expect_equal(trimws(readLines(f)), c("one","two"))
})

test_that("dates and times from other programs", {
    day = as.Date("2026-03-05")
    expect_equal(ez.date(as.numeric(day), origin="R"), day); expect_equal(ez.date(as.numeric(as.POSIXct("2026-03-05 12:00", tz="UTC"))*1000, origin="Javascript"), day)
    expect_equal(ez.date("2026-03-05", format="%Y-%m-%d"), day)
    # old scripts have ori=, which R completes to origin=
    expect_equal(ez.date(as.numeric(day), ori="r"), day); expect_equal(ez.time(.5, ori="excel"), .5); expect_equal(ez.time(43200), .5)
    expect_error(ez.date(1, origin="SAS"), "origin must be"); expect_error(ez.time(1, origin="R"), "origin must be")
    expect_equal(ez.date(c(day,NA)), c(day,NA)); expect_equal(ez.date(as.POSIXct("2026-03-05 23:30", tz="America/New_York")), day); expect_equal(ez.date(c(NA,NA)), as.Date(c(NA,NA))); expect_error(ez.date(TRUE))
    # an SPSS time column (hms, difftime) counts seconds, whatever the unit it is shown in
    for (x in list(as.difftime(45000, units="secs"), as.difftime(12.5, units="hours"), hms::hms(45000))) {
        expect_equal(ez.time(x), 12.5/24); expect_equal(as.character(ez.time(x, out.type="times")), "12:30:00")
    }
    expect_equal(as.character(ez.time(.5, origin="Excel", out.type="time")), "12:00:00"); expect_equal(as.character(ez.time("5:20 pm", format="%I:%M %p", out.type="time")), "17:20:00")
})

test_that("ages", {
    d = as.Date(c("2000-01-01","2000-12-31")); e = as.Date(c("2020-01-01","2020-01-01"))
    expect_equal(ez.age(d, e, precise=FALSE), c(20,19)); expect_equal(ez.age(d, e, units="months", precise=FALSE), c(240,228))
    expect_error(ez.age("2000-01-01", e), "Date class"); expect_error(ez.age(d[1], e[1], units="weeks"), "Unrecognized units")
    out = printed(r <- ez.age(e, d)); expect_true(all(is.na(r))); expect_match(out, "NA generated", all=FALSE)
})

test_that("numbers, blanks and missing values in data frames and lists", {
    d = data.frame(a=c("1","x"), b=c("2","3"))
    expect_equal(ez.num(d, force=TRUE), data.frame(a=c(1,NA), b=c(2,3))); expect_equal(ez.num(d, "b")$b, 2:3); expect_equal(ez.num(list("1","2")), 1:2)
    expect_identical(ez.num(c("",NA)), c(NA_real_,NA_real_))
    expect_equal(ez.str(d, "b"), d); expect_equal(ez.str(data.frame(a=1:2,b=3:4), "b"), data.frame(a=1:2,b=c("3","4")))
    expect_null(ez.2na(NULL)); expect_equal(ez.2na("a"), "a"); expect_true(is.empty(list()))
    x = ez.labelvar(ez.labelval(c("f "," m",""), c(" Female"="f")), " Sex "); y = ez.2na(x)
    expect_equal(as.vector(y), c("f","m",NA)); expect_equal(ez.labelvar(y), "Sex"); expect_equal(attr(y,"labels"), c(Female="f"))
    # numeric codes stay numbers
    expect_equal(attr(ez.2na(ez.labelval(factor(c("1","2")), c("no "=1,yes=2))),"labels"), c(no=1,yes=2))
})

test_that("text functions, all options", {
    expect_equal(ez.trim(" a b ","left"), "a b "); expect_equal(ez.trim(" a b ","right"), " a b"); expect_equal(ez.trim(" a b ","both"), "a b")
    expect_equal(ez.trim(data.frame(a=c(" x","y "),b=1:2)), data.frame(a=c("x","y"),b=1:2))
    expect_equal(ez.strreplace("a.a.a",".","-",once=TRUE), "a-a.a"); expect_equal(ez.regexprep("abab","b","-",once=TRUE), "a-ab")
    expect_equal(ez.regexp("abc","x",split=TRUE), list(start=NULL,end=NULL,match=NULL,split="abc"))
    expect_warning(expect_warning(r <- ez.regexp(c("abc","b"), c("b","c")), "'pattern'"), "'x'"); expect_equal(r$match, "b")
    expect_error(ez.regexp(NA_character_,"a"), "NA"); expect_error(ez.regexprep(1,"a","b"), "character"); expect_error(ez.regexprep("a",1,"b"), "character")
})

test_that("matrix functions reject wrong sizes", {
    expect_null(ez.repmat(c(),2)); expect_error(ez.repmat("a",2), "numeric"); expect_error(ez.repmat(1,1:2), "single integers"); expect_equal(dim(ez.repmat(1:2,0)), c(0L,0L))
    expect_equal(ez.repmat(matrix(1:4,2),1,2), cbind(matrix(1:4,2),matrix(1:4,2)))
    expect_equal(ez.reshape(1:6,2), matrix(1:6,2)); expect_error(ez.reshape(1:6,4,2), "n\\*m"); expect_error(ez.arrayfun(sum), "Empty list")
    expect_equal(ez.find(c(TRUE,FALSE,TRUE)), c(1,3)); expect_equal(ez.find(matrix(c(0,1,1,0),2)), cbind(row=c(2,1),col=c(1,2)))
})

test_that(".cmd names the variables of a cmd by the letters of the form", {
    groups = c("y~x","y~x|z","y~x|z,a","y~x+a+b"); lms = .cmd.regression(4); person = c("y~x/g","y~x|z/g","y~x|z,a/g")
    expect_equal(.cmd("mpg~cyl|am",groups,mtcars), list(y="mpg",x="cyl",z="am",covar=NULL,bars=1,vars=c("mpg","cyl","am")), ignore_attr=TRUE)
    expect_equal(.cmd("mpg~cyl|am,vs",groups,mtcars)[c("y","x","z","a")], list(y="mpg",x="cyl",z="am",a="vs")); expect_equal(.cmd("mpg~cyl+wt+hp",groups,mtcars)$covar, c("wt","hp"))
    expect_equal(.cmd("mpg~wt+hp+qsec||am",lms), list(y="mpg",x="wt",z="am",covar=c("hp","qsec"),bars=2,vars=c("mpg","wt","hp","qsec","am")), ignore_attr=TRUE)
    for (n in 0:4) expect_equal(.cmd(paste0("y~x",strrep("|",n),if (n) "z"),lms)$bars, n)
    d = data.frame(Final.Mem=1, Att_1=1, b2=1, c=1, ID=1)
    expect_equal(.cmd("Final.Mem~Att_1/ID",person,d)[c("y","x","g")], list(y="Final.Mem",x="Att_1",g="ID")); expect_equal(.cmd("Final.Mem~Att_1|b2,c/ID",person,d)[c("y","x","z","a","g")], list(y="Final.Mem",x="Att_1",z="b2",a="c",g="ID"))
    expect_equal(.cmd("v|vv",c("x","x|z"))[c("x","z")], list(x="v",z="vv"))
    # spaces do not matter
    for (cmd in c("mpg~cyl|am, vs"," mpg ~ cyl | am , vs ","mpg~cyl|\tam,vs")) expect_equal(.cmd(cmd,groups,mtcars), .cmd("mpg~cyl|am,vs",groups,mtcars))
    expect_equal(.cmd(" mpg ~ wt + hp || am ",lms), .cmd("mpg~wt+hp||am",lms)); expect_equal(.cmd("Final.Mem ~ Att_1 | b2 / ID",person,d), .cmd("Final.Mem~Att_1|b2/ID",person,d))
    # selections as in ez.colsel, with spaces only in quotes
    expect_equal(.cmd("mpg~c(wt, hp)+a:b",lms)[c("x","covar")], list(x="c(wt,hp)",covar="a:b")); expect_equal(.cmd("mpg~wt, hp",lms)$x, "wt,hp"); expect_equal(.cmd("mpg ~ starts_with('a b')",lms)$x, "starts_with('a b')")
})

test_that(".cmd stops for what a function does not accept, and says what it does", {
    groups = c("y~x","y~x|z","y~x|z,a","y~x+a+b"); lms = .cmd.regression(3)
    for (cmd in c("mpg","mpg~","","mpg|cyl","mpg~cyl+wt|am","mpg~cyl|am,vs,gear","mpg~cyl,am","mpg~cyl|am|vs","mpg~cyl||am","mpg~cyl/am")) expect_error(.cmd(cmd,groups,mtcars), '"y~x|z,a"', fixed=TRUE)
    for (cmd in c("mpg|wt","mpg||wt","mpg|wt~am","mpg~wt||am+hp","mpg~wt||||am","mpg~wt+","mpg~+wt")) expect_error(.cmd(cmd,lms), "cannot be used here.*see \\?ez.cmd")
    expect_error(.cmd("mpg~cyll",groups,mtcars), "no column cyll"); expect_error(.cmd("mpg~cyl|amm",groups,mtcars), "no column amm"); expect_error(.cmd("mpg~cyl|am vs",groups,mtcars), "no column amvs"); expect_error(.cmd("mpg~cyl,id",c("y~x/g","y~x|z/g"),mtcars), "cannot be used here"); expect_error(.cmd(c("a","b"),"x"), "one text")
    expect_error(ez.scatterplot2(mtcars,"mpg~wt||am,vs"), "cannot be used here"); expect_error(ez.countplot(mtcars,"am/vs"), "cannot be used here")
    expect_error(ez.barplot(mtcars,"mpg"), "cannot be used here"); expect_error(ez.anovas1b(mtcars,"mpg~cyl|am"), "cannot be used here")
})

test_that("?ez.cmd lists the forms that each function accepts", {
    text = printed(ez.guide("ez.cmd")); d = mtcars
    for (f in c("ez.barplot","ez.lineplot","ez.violinplot","ez.xyplot","ez.hist","ez.piechart","ez.scatterplot","ez.scatterplot2","ez.anovas1b","ez.lms","ez.logistics","ez.fishers")) {
        said = tryCatch(get(f)(d,"~"), error=conditionMessage); forms = regmatches(said, gregexpr('"[^"]+"', said))[[1]][-1]
        line = text[startsWith(trimws(text), paste0(f," "))][1]
        expect_equal(strsplit(trimws(sub(f,"",line,fixed=TRUE))," +")[[1]], gsub('"',"",forms), info=f)
    }
})

test_that("choices are words, and a number or another word lists them", {
    f = tempfile(fileext=".sav"); on.exit(unlink(f)); ez.saves(data.frame(a=1:2), f)
    expect_error(ez.p(.03, 2), 'p.style is one of "value", "sign", "p", "star", "raw", not 2', fixed=TRUE); expect_error(ez.trim("a", 4), '"all", "both"'); expect_error(ez.zresid(lm(mpg~wt,mtcars), 1), '"standard"')
    expect_error(ez.reads(f, 3), '"text", not 3'); expect_error(ez.reads2(f, labels=1), '"number"'); expect_error(ez.clear("x"), '"console", "vars", "plot"'); expect_error(ez.clear(1), "not 1")
    expect_error(ez.piechart(mtcars, "cyl", n.type=1), '"n.pct"'); expect_error(ez.countplot(mtcars, "cyl|am", n.type="x"), '"n.pct"'); expect_error(ez.anovas1b(iris, "Sepal.Length~Species", p.style=2), "p.style is one of")
})
