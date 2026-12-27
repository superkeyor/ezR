test_cases(list(
    readt = function() {f = tempfile(fileext=".csv"); on.exit(unlink(f)); ez.savet_new(data.frame(A=1:3,`b c`=c("x",NA,"z"),check.names=FALSE), f); list(ez.readt(f), ez.readt(f,tolower=TRUE,skip.rows=-1))},
    excel = function() {
        f = tempfile(fileext=".xlsx"); on.exit(unlink(f)); file.create(f)
        ez.savexlist(list(one=data.frame(a=1:2,b=c("x",".")), two=data.frame(d=c(1.5,NA),e=as.Date("2020-01-01")+0:1)), f, row.names=FALSE)
        one = ez.readx(f); l = ez.readxlist(f, print2scr=FALSE)
        ez.savex(data.frame(q=c(TRUE,FALSE),r=c(FALSE,FALSE)), f, row.names=TRUE)
        list(one, l, ez.readx(f))
    },
    spss = function() {
        f = tempfile(fileext=".sav"); on.exit(unlink(f)); file.create(f)
        ez.saves(labelled_df(), f)
        lapply(list(a2=ez.reads(f), a1=ez.reads(f,atm2fac=1), a3=ez.reads(f,atm2fac=3)), function(d) list(d=as.data.frame(lapply(d,as.character)), attr=lapply(d,function(v) attributes(v)[c("label","labels","levels")])))
    },
    spss2 = function() {
        f = tempfile(fileext=".sav"); on.exit(unlink(f)); file.create(f)
        ez.saves(labelled_df(), f)
        lapply(ez.reads2(f), as.character)
    },
    # what is saved must come back: codes that do not start at 1, user-defined missing, labels of text, an empty column
    spss_codes = function() {
        f = tempfile(fileext=".sav"); on.exit(unlink(f)); file.create(f)
        d = data.frame(id=1:3, empty=NA_real_, when=as.Date("2026-01-01")+0:2)
        d$sex = ez.setlabels(c(0,1,1), c(girl=0,boy=1)); d$rate = ez.setlabel(ez.setlabels(c(1,5,9), c(low=1,high=5,refused=9)), "Rating")
        d$fac = factor(c(0,2,2)); d$grp = factor(c("lo","hi","hi")); d$txt = ez.setlabels(c("f","m","f"), c(Female="f",Male="m"))
        d$miss = haven::labelled_spss(c(1,2,9), c(yes=1,no=2,refused=9), na_values=9)
        ez.saves(d, f)
        one = function(...) lapply(ez.reads(f, ...), function(v) list(class(v), as.character(v), attr(v,"labels",exact=TRUE), attr(v,"label",exact=TRUE)))
        list(one(atm2fac=1), one(), one(atm2fac=3), one(atm2fac=1,usrna=FALSE)$miss)
    },
    parquet_rds = function() {
        f = tempfile(); g = tempfile(); on.exit(unlink(c(f,g))); d = data.frame(a=1:2,b=c("x","y"))
        ez.savep(d,f); p = data.frame(ez.readp(f)); pl = ez.readplist(list(f,f))
        ez.saver(d,g); list(p, pl, ez.readr(g))
    },
    matlab = function() {f = tempfile(fileext=".mat"); on.exit(unlink(f)); file.create(f); v1 = c(1,2,3); v2 = matrix(1:4,2); ez.savem("v1,v2",f); m = R.matlab::readMat(f); list(m$v1, m$v2)},
    xlcol = function() list(unname(ez.xlcolconv(c("A","Z","AA","ABC"))), unname(ez.xlcolconv(c(1,26,27,731))))
))

test_that("ez.log copies the output to a file", {
    f = tempfile(); on.exit(unlink(f))
    printed({ez.logon(f); cat("inside\n"); ez.logoff()}); cat("")
    expect_match(paste(readLines(f), collapse=" "), "log on at.*inside.*log off at"); expect_equal(sink.number(), 0)
    printed({ez.log(f, mode="w", timestamp=FALSE); cat("new\n"); ez.log(status=FALSE, timestamp=FALSE)})
    expect_equal(readLines(f), "new")
})

test_that("ez.type, ez.edit and ez.resavex pass the file on", {
    f = tempfile(fileext=".txt"); on.exit(unlink(f)); writeLines("text", f); seen = NULL
    old = options(pager=function(files, ...) seen <<- c(seen, readLines(files)), editor=function(file, ...) seen <<- c(seen, basename(file)))
    on.exit(options(old), add=TRUE)
    ez.type(f); ez.edit(f); expect_equal(seen, c("text", basename(f)))
    calls = record("ez.run", "ezR"); ez.resavex(f)
    expect_match(calls$list[[1]][[2]], basename(f), fixed=TRUE); expect_match(calls$list[[1]][[2]], "^\\s*osascript")
})

test_that("options for reading SPSS files", {
    f = tempfile(fileext=".sav"); on.exit(unlink(f)); file.create(f)
    d = data.frame(ID=1:3, Txt=c("a",""," c")); d$Sex = ez.setlabels(c(0,1,1), c(girl=0,boy=1)); d$Long = strrep("x", c(300,2,2))
    expect_match(printed(ez.saves(d,f)), "Long: some values", all=FALSE)
    for (read in list(ez.reads, ez.reads2)) {
        r = read(f,tolower=TRUE); expect_named(r, c("id","txt","sex","long")); expect_equal(as.character(r$txt), c("a",NA,"c")); expect_equal(as.character(r$sex), c("0","1","1")); expect_equal(ez.getlabels(r$sex), c("0"="girl","1"="boy"))
        expect_s3_class(read(f,stringsAsFactors=TRUE)$Txt, "factor"); expect_equal(as.character(read(f,blanks.as.na=FALSE)$Txt), c("a","","c")); expect_type(read(f,atm2fac=1)$Sex, "double"); expect_equal(as.character(read(f,atm2fac=3)$Sex), c("girl","boy","boy"))
    }
    # read, save, read: nothing changes
    a = ez.reads(f); g = tempfile(fileext=".sav"); on.exit(unlink(g), add=TRUE); ez.saves(a,g); expect_equal(ez.reads(g), a)
    expect_equal(nchar(ez.reads(f)$Long), c(255,2,2)); expect_s3_class(ez.reads(f), "data.frame", exact=TRUE)
})

test_that("options for text, Excel and MATLAB files", {
    f = tempfile(fileext=".txt"); g = tempfile(fileext=".xlsx"); m = tempfile(); on.exit(unlink(c(f,g,paste0(m,".mat"))))
    d = data.frame(Aa=c("x"," y",""), B=1:3)
    ez.savet(d,f,sep="\t"); expect_equal(read.delim(f)$B, 1:3); ez.savet(d,f,col.names=FALSE); expect_length(readLines(f), 3)
    ez.savex(d,g); expect_named(ez.readx(g,tolower=TRUE), c("aa","b")); expect_equal(ez.readx(g)$Aa, c("x","y",NA)); expect_equal(ez.readx(g,blanks.as.na=FALSE)$Aa[1:2], c("x","y")); expect_s3_class(ez.readx(g,stringsAsFactors=TRUE)$Aa, "factor")
    expect_match(printed(ez.readxlist(g)), "Sheet1", all=FALSE)
    flag = c(TRUE,FALSE); ez.savem("flag",m); expect_equal(as.vector(R.matlab::readMat(paste0(m,".mat"))$flag), c(1,0)); expect_error(ez.savem("no_such_variable",m), "Not found")
    h = tempfile(fileext=".csv"); on.exit(unlink(h), add=TRUE); writeLines(c("a,a","1,2"), h); expect_match(printed(r <- ez.readt(h,check.names=FALSE)), "Duplicated", all=FALSE); expect_named(r, c("a","a.1"))
})

test_that("the save functions refuse the wrong kind of data and old argument names", {
    f = tempfile(fileext=".csv"); g = tempfile(fileext=".xlsx"); d = data.frame(a=1:2)
    for (save in list(ez.savet, ez.savex, ez.savexlist, ez.saves)) expect_error(save(mean, g), "Cannot save this")
    expect_error(ez.savexlist(d, g), "list of data frames"); expect_error(ez.saves(1:3, g), "a data frame")
    # path and data the wrong way round
    expect_error(ez.savex(g, d), "path must be one file name"); expect_error(ez.savem("x.mat", d), "path must be one file name")
    # an old file= must not end in ... and write the default file
    old = setwd(tempdir()); on.exit(setwd(old)); before = list.files()
    for (save in list(ez.savet, ez.savex, ez.savexlist)) expect_error(save(if (identical(save, ez.savexlist)) list(d) else d, file=g))
    expect_error(ez.readt(file=f)); expect_error(ez.readx(file=g)); expect_error(ez.vx(d, file=g, debug=FALSE)); expect_error(ez.export(file=f))
    expect_equal(list.files(), before); expect_false(any(file.exists(f, g)))
})
