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
        lapply(list(a2=ez.reads(f), a1=ez.reads(f,labels="number"), a3=ez.reads(f,labels="text")), function(d) list(d=as.data.frame(lapply(d,as.character)), attr=lapply(d,function(v) attributes(v)[c("label","labels","levels")])))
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
        d$sex = ez.labelval(c(0,1,1), c(girl=0,boy=1)); d$rate = ez.labelvar(ez.labelval(c(1,5,9), c(low=1,high=5,refused=9)), "Rating")
        d$fac = factor(c(0,2,2)); d$grp = factor(c("lo","hi","hi")); d$txt = ez.labelval(c("f","m","f"), c(Female="f",Male="m"))
        d$miss = haven::labelled_spss(c(1,2,9), c(yes=1,no=2,refused=9), na_values=9)
        ez.saves(d, f)
        one = function(...) lapply(ez.reads(f, ...), function(v) list(class(v), as.character(v), attr(v,"labels",exact=TRUE), attr(v,"label",exact=TRUE)))
        list(one(labels="number"), one(), one(labels="text"), one(labels="number",usrna=FALSE)$miss)
    },
    parquet_rds = function() {
        f = tempfile(); g = tempfile(); on.exit(unlink(c(f,g))); d = data.frame(a=1:2,b=c("x","y"))
        ez.savep(d,f); p = data.frame(ez.readp(f)); pl = ez.readplist(list(f,f))
        ez.saver(d,g); list(p, pl, ez.readr(g))
    },
    matlab = function() {f = tempfile(fileext=".mat"); on.exit(unlink(f)); file.create(f); v1 = c(1,2,3); v2 = matrix(1:4,2); ez.savem("v1,v2",f); m = R.matlab::readMat(f); list(m$v1, m$v2)},
    xlcol = function() list(unname(ez.xlcolconv(c("A","Z","AA","ABC"))), unname(ez.xlcolconv(c(1,26,27,731))))
))

test_that("ez.logon copies the output to a file", {
    f = tempfile(); on.exit(unlink(f))
    printed({ez.logon(f); cat("inside\n"); ez.logoff()}); cat("")
    expect_match(paste(readLines(f), collapse=" "), "log on at.*inside.*log off at"); expect_equal(sink.number(), 0)
    printed({ez.logon(f, mode="w", timestamp=FALSE); cat("new\n"); ez.logoff()})
    expect_equal(readLines(f), "new")
})

test_that("ez.type, ez.edit and ez.resavex pass the file on", {
    f = tempfile(fileext=".txt"); on.exit(unlink(f)); writeLines("text", f); seen = NULL
    old = options(pager=function(files, ...) seen <<- c(seen, readLines(files)), editor=function(file, ...) seen <<- c(seen, basename(file)))
    on.exit(options(old), add=TRUE)
    ez.type(f); ez.edit(f); expect_equal(seen, c("text", basename(f)))
    calls = record("ez.run", "Rez"); ez.resavex(f)
    expect_match(calls$list[[1]][[2]], basename(f), fixed=TRUE); expect_match(calls$list[[1]][[2]], "^\\s*osascript")
})

test_that("options for reading SPSS files", {
    f = tempfile(fileext=".sav"); on.exit(unlink(f)); file.create(f)
    d = data.frame(ID=1:3, Txt=c("a",""," c")); d$Sex = ez.labelval(c(0,1,1), c(girl=0,boy=1)); d$Long = strrep("x", c(300,2,2)); d$ID = ez.labelvar(d$ID, "Number")
    ez.saves(d,f)
    for (read in list(ez.reads, ez.reads2)) {
        r = read(f,tolower=TRUE); expect_named(r[1:4], c("id","txt","sex","long")); expect_equal(as.character(r$txt), c("a",NA,"c")); expect_equal(as.character(r$sex), c("0","1","1")); expect_equal(ez.labelval(r$sex), c("0"="girl","1"="boy")); expect_equal(ez.labelvar(r)[["id"]], "Number")
        expect_s3_class(read(f,stringsAsFactors=TRUE)$Txt, "factor"); expect_equal(as.character(read(f,blanks.as.na=FALSE)$Txt), c("a","","c")); expect_type(read(f,labels="number")$Sex, "double"); expect_equal(as.character(read(f,labels="text")$Sex), c("girl","boy","boy"))
    }
    # read, save, read: nothing changes
    a = ez.reads(f); g = tempfile(fileext=".sav"); on.exit(unlink(g), add=TRUE); ez.saves(a,g); expect_equal(ez.reads(g), a)
    expect_equal(nchar(ez.reads(f)$Long), c(300,2,2)); expect_s3_class(ez.reads(f), "data.frame", exact=TRUE)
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

test_that("ez.readt reads blanks and spaces like ez.readx", {
    f = tempfile(fileext=".csv"); g = tempfile(fileext=".xlsx"); on.exit(unlink(c(f,g)))
    writeLines(c("id,score,city,code","1,10, Rome,a","2,.,Oslo ,NA","3,12,,-9"), f); d = ez.readt(f)
    expect_equal(d, data.frame(id=1:3, score=c(10L,NA,12L), city=c("Rome","Oslo",NA), code=c("a",NA,"-9"))); expect_equal(ez.readt(f, skip.rows=3), d[c(1,3),], ignore_attr=TRUE)
    d = ez.readt(f, blanks.as.na=FALSE); expect_equal(d$score, c("10",".","12")); expect_equal(d$city, c("Rome","Oslo","")); expect_equal(d$code, c("a",NA,"-9"))
    expect_equal(ez.readt(f, na.strings="-9")$code, c("a","NA",NA)); expect_equal(levels(ez.readt(f, stringsAsFactors=TRUE)$city), c("Oslo","Rome"))
    ez.savex(data.frame(city=c(" Rome","Oslo ","",".")), g); expect_equal(ez.readx(g)$city[1:2], ez.readt(f)$city[1:2])
})

test_that("an empty sheet is an empty data frame", {
    f = tempfile(fileext=".xlsx"); on.exit(unlink(f)); wb = openxlsx::createWorkbook(); openxlsx::addWorksheet(wb,"none"); openxlsx::addWorksheet(wb,"some"); openxlsx::writeData(wb,"some",data.frame(a=1)); openxlsx::saveWorkbook(wb,f)
    expect_warning(d <- ez.readx(f), "No data"); expect_equal(d, data.frame()); l = suppressWarnings(ez.readxlist(f, print2scr=FALSE)); expect_equal(l, list(none=data.frame(), some=data.frame(a=1)))
})

test_that("ez.saves: a single row, and long text", {
    f = tempfile(fileext=".sav"); on.exit(unlink(f)); d = data.frame(a=1,b="x"); ez.saves(d,f); expect_equal(ez.reads(f), d, ignore_attr=TRUE)
    d = data.frame(a=c(1,NA),b=c(strrep("y",300),NA)); ez.saves(d,f); expect_equal(nchar(ez.reads(f)$b[1]), 300)
})

test_that("labels of an SPSS file are right for every way to read it", {
    f = tempfile(fileext=".sav"); on.exit(unlink(f)); set.seed(1)
    for (i in 1:20) {
        # codes without data, codes without a label, labels in any order, two codes with the same label
        codes = as.numeric(sort(sample(0:12, sample(3:6,1)))); labs = stats::setNames(codes, paste0("L",codes %% 10))[sample(length(codes), length(codes)-i%%2)]
        x = sample(rep(sample(codes, length(codes)-i%%3), length.out=12)); haven::write_sav(data.frame(v=haven::labelled(x,labs,"V")), f)
        truth = as.character(haven::as_factor(haven::read_sav(f)$v, levels="default"))
        for (d in list(ez.reads(f), ez.reads(f,labels="number"), ez.reads(f,labels="text"), ez.reads2(f), ez.reads2(f,labels="number"), ez.reads2(f,labels="text"), ez.2factor(ez.reads(f)), ez.factorder(ez.reads(f),"v","za")))
            {r = ez.2label(d)$v; expect_equal(as.character(r), truth); expect_equal(ez.labelvar(r), "V")}
        # and after it was saved again
        d = ez.reads(f); ez.saves(d,f); expect_equal(ez.reads(f), d)
    }
    # the levels are in the order of the codes, not of the alphabet
    haven::write_sav(data.frame(v=haven::labelled(c(10,2,1,3),c(never=1,rare=2,some=3,always=10))), f); expect_equal(levels(ez.reads(f,labels="text")$v), c("never","rare","some","always"))
    # text that is numbers
    haven::write_sav(data.frame(v=haven::labelled(c("1","2","10"),c(one="1",two="2",ten="10"))), f)
    d = ez.reads(f); expect_equal(as.character(ez.2label(d)$v), c("one","two","ten")); ez.saves(d,f); expect_equal(as.character(ez.2label(ez.reads(f))$v), c("one","two","ten"))
})

test_that("without a name, files are saved in the current folder under a fixed name", {
    folder = tempfile(); dir.create(folder); old = setwd(folder); on.exit({setwd(old); unlink(folder,recursive=TRUE)})
    ez.savet(iris); ez.savex(iris); expect_invisible(ez.corrmatrix(mtcars[1:3])); expect_visible(ez.corrmatrix(mtcars[1:3],path=NULL))
    printed(ez.gallery(pattern="pie", width=300, height=200, open=FALSE)); printed({ez.logon(); ez.logoff()})
    expect_setequal(list.files(), c("RData.csv","RData.xlsx","CorrMatrix.xlsx","Rez_gallery.png","log.txt"))
    # as in the version for CRAN
    printed(ez.gallery(NULL, "pie", width=300, height=200, open=FALSE)); expect_length(list.files(), 5)
})
