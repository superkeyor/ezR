test_cases(list(
    paths = function() list(ez.joinpath("a","b/","c"), ez.splitpath("/x/y/z.tar.gz"), ez.parentdir("/x/y")),
    files = function() {
        d = tempfile(); dir.create(d); on.exit(unlink(d, recursive=TRUE)); j = function(...) file.path(d, ...)
        ez.mkdir(j("s1","s2")); writeLines("hi", j("f.txt"))
        ez.cp(j("f.txt"), j("s1")); ez.cp(j("f.txt"), j("new","g.txt")); ez.mv(j("new","g.txt"), j("s1","s2")); ez.rn(j("f.txt"), j("h.txt")); ez.cp(j("s1"), j("copy"))
        before = sort(list.files(d, recursive=TRUE)); ls = ez.ls(d, full=FALSE); dirs = ez.lsd(d); n = length(ez.fls(d)); ez.rm(j("s1"))
        list(before, ls, dirs, n, sort(list.files(d, recursive=TRUE)))
    },
    eval = function() {z = 4; list(ez.eval("z+1"), ez.esp("{z}*2"), ez.sprintf("v={z}"), printed(ez.pprint("hey","red")))},
    retry = function() {e = new.env(); e$n = 0; suppressMessages(ez.retry({e$n = e$n+1; if (e$n<3) stop("no", call.=FALSE) else e$n}, pause=0))},
    env = function() {old = options(repos=c(CRAN="x"), debug=TRUE, warn=1); on.exit(options(old)); list(printed(ez.repo("2024-01-15")), unname(getOption("repos")), printed(ez.debug(0)), getOption("debug"), printed(ez.warn(1)), getOption("warn"))}
))

test_that("paths, folders and system information", {
    d = normalizePath(tempfile("d"), mustWork=FALSE); dir.create(d); d = normalizePath(d); old = ez.cwd(); on.exit({ez.cd(old); unlink(d, recursive=TRUE)})
    ez.cd(d); expect_equal(normalizePath(ez.pwd()), d); expect_equal(normalizePath(getwd()), d)
    writeLines("x", "a.txt"); expect_true(ez.exists("a.txt")); expect_false(ez.exists("b.txt"))
    Sys.setenv(EZR_TEST=d); on.exit(Sys.unsetenv("EZR_TEST"), add=TRUE)
    expect_equal(ez.fullpath("$EZR_TEST/a.txt"), file.path(d,"a.txt") |> normalizePath()); expect_equal(ez.fp("%EZR_TEST%/*.txt"), file.path(d,"a.txt") |> normalizePath())
    # Windows needs a special right for links
    if (ez.getos()!="Windows") {ez.lns("a.txt","link.txt"); expect_equal(readLines("link.txt"), "x")}
    expect_equal(ez.getos(), c(Darwin="Darwin",Windows="Windows",Linux="Linux")[[Sys.info()[["sysname"]]]])
    expect_equal(ez.path(), search()); expect_equal(ez.which("lm"), find("lm")); expect_s3_class(ez.session(), "sessionInfo")
    expect_message(ez.env(), .libPaths()[1], fixed=TRUE); expect_error(ez.error("bad thing"), "bad thing")
    expect_equal(ez.run(paste(shQuote(file.path(R.home("bin"),"Rscript")), "-e 1+1"), intern=TRUE), "[1] 2")
    expect_match(printed(ez.ver("tools")), "file_ext", all=FALSE); out = printed(suppressMessages(ez.ver())); expect_match(out, "ggplot2", all=FALSE)
})

test_that("the folder of the running script", {
    d = tempfile("s"); dir.create(d); d = normalizePath(d); on.exit(unlink(d, recursive=TRUE)); writeLines("cat('shared here\\n')", file.path(d,"shared.R"))
    out = run_r("cat(ez.csf(),'\\n'); cat(ez.csd(),'\\n'); ez.go(); cat(getwd(),'\\n')", dir=d)
    expect_equal(normalizePath(out[1:2]), c(file.path(d,"script.R") |> normalizePath(), d)); expect_equal(out[3], "shared here"); expect_equal(normalizePath(out[4]), d)
    # source()d in the console, and no script at all
    s = file.path(d,"sourced.R"); writeLines("cat(basename(ez.csf()),'\\n')", s)
    expect_equal(run_r(sprintf("source('%s')", gsub("\\","/",s,fixed=TRUE)), script=FALSE), "sourced.R")
    expect_equal(run_r("cat(ez.csf()=='', ez.csd()==getwd(), '\\n')", script=FALSE), "TRUE TRUE")
})

test_that("exit, ez.clear, ez.unload and ez.pause", {
    expect_equal(run_r("cat('before\\n'); exit(); cat('after\\n')"), "before")
    expect_equal(tail(run_r("a = 1; b = 2; ez.clear(var='a'); cat(ls(),'\\n'); ez.clear('vars'); cat(length(ls()),'\\n')"), 2), c("b","0"))
    expect_equal(tail(run_r("library(tools); ez.unload('tools'); cat('\\n', 'package:tools' %in% search(), '\\n')"), 1), "FALSE")
    f = tempfile(fileext=".R"); on.exit(unlink(f)); writeLines("suppressPackageStartupMessages(library(ezR)); ez.pause(); cat('\\ngoes on\\n')", f)
    expect_match(system2(file.path(R.home("bin"),"Rscript"), shQuote(f), input="", stdout=TRUE), "goes on", all=FALSE)
})

test_that("ez.install, ez.require and ez.remove, with a small package in a folder as repository", {
    d = tempfile("repo"); src = file.path(d,"src","contrib"); lib = file.path(d,"lib"); pkg = file.path(d,"tinypkg"); on.exit(unlink(d, recursive=TRUE))
    for (x in c(src,lib,pkg)) dir.create(x, recursive=TRUE)
    writeLines(c("Package: tinypkg","Version: 1.0","Title: T","Description: D.","License: GPL-3","Author: A","Maintainer: A <a@example.com>"), file.path(pkg,"DESCRIPTION"))
    writeLines("export(tiny)", file.path(pkg,"NAMESPACE")); dir.create(file.path(pkg,"R")); writeLines("tiny = function() 1", file.path(pkg,"R","t.R"))
    old = setwd(src); system2(file.path(R.home("bin"),"R"), c("CMD","build",shQuote(pkg)), stdout=FALSE, stderr=FALSE); setwd(old); tools::write_PACKAGES(src, type="source")
    q = function(x) gsub("\\","/",normalizePath(x),fixed=TRUE)
    out = run_r(sprintf(".libPaths(c('%s',.libPaths())); options(repos=c(CRAN='file:///%s'), pkgType='source')", q(lib), sub("^/","",q(d))),
        "have = function() 'tinypkg' %in% rownames(installed.packages(noCache=TRUE))",
        "ez.install('tinypkg', quiet=TRUE); cat('\\nRES', have(), '\\n'); ez.remove('tinypkg'); cat('\\nRES', have(), '\\n')",
        "ez.require('tinypkg'); cat('\\nRES', tiny(), '\\n'); ez.unload('tinypkg'); ez.uninstall('tinypkg'); cat('\\nRES', have(), '\\n')")
    expect_equal(grep("^RES", out, value=TRUE), paste("RES", c("TRUE","FALSE","1","FALSE")))
})

test_that("ez.github and ez.updateself install from GitHub", {
    calls = record("install_github", "remotes"); ez.github("a/b", force=TRUE); expect_equal(calls$list, list(list("install_github","a/b",force=TRUE)))
    # force: also where the source of ezR is on this computer, which would publish it
    # the test runs on the user's computer too: in the library of uvr it would really upgrade
    out = run_r("stopifnot(is.null(ezR:::.uvr.project()))", "testthat::with_mocked_bindings(ez.updateself(force=TRUE), install_github=function(repo, ...) cat('RES', repo, '\\n'), .package='remotes')")
    expect_match(out, "RES superkeyor/ezR", all=FALSE); expect_match(out, "Please restart", all=FALSE)
})

test_that("in a library of uvr, packages are installed and removed by uvr", {
    d = tempfile("uvr"); lib = file.path(d,".uvr","library"); dir.create(lib, recursive=TRUE); old = .libPaths(); on.exit({.libPaths(old); unlink(d, recursive=TRUE)})
    .libPaths(c(lib, old)); expect_null(ezR:::.uvr.project())
    toml = c('[project]','name = "t"','','[dependencies]','aa = "*"','"b.b" = { git = "u/bb" }','','[dev-dependencies]','cc = "*"','','[resolution]','exclude-newer = "2026-01-01"')
    writeLines(toml, file.path(d,"uvr.toml")); writeLines(sprintf('name = "%s"', c("aa","b.b","cc","dep")), file.path(d,"uvr.lock"))
    expect_equal(normalizePath(ezR:::.uvr.project()), normalizePath(d)); expect_equal(names(ezR:::.uvr.asked(d)), c("aa","b.b","cc"))
    ran = list(); other = list(); fake = function(name) function(...) {other[[length(other)+1]] <<- c(list(name), list(...)); invisible(NULL)}
    local_mocked_bindings(.uvr=function(project, args) {
        ran[[length(ran)+1]] <<- args
        if (args[1]=="remove") writeLines(sprintf('name = "%s"', setdiff(c("aa","b.b","cc","dep"), setdiff(args,"cc"))), file.path(d,"uvr.lock"))
        invisible(NULL)
    }, install.packages=fake("install"), remove.packages=fake("remove"))
    local_mocked_bindings(install_github=fake("github"), .package="remotes")

    ez.install(c("x","y")); ez.install("x", quiet=TRUE); ez.install("x", dependencies=NA); ez.github("u/new"); ez.github("u/bb")
    expect_equal(ran, list(c("add","x","y"), c("add","-q","x"), c("add","x"), c("add","u/new"), c("add","u/bb"), c("update","b.b"))); expect_length(other, 0)
    # what uvr cannot do
    ran = list()
    expect_message(ez.install("x", dependencies=TRUE), "Not installed by uvr"); expect_message(ez.install("x", lib="l"), "Not installed by uvr"); expect_message(ez.install("x", "l"), "Not installed by uvr")
    expect_message(ez.install("x", repo="latest"), "Not installed by uvr"); expect_message(ez.install("x_1.0.tar.gz"), "Not installed by uvr")
    expect_message(ez.github("a/b", force=TRUE), "Not installed by uvr"); expect_message(ez.github("a/b/sub"), "Not installed by uvr")
    expect_length(ran, 0); expect_equal(sapply(other, `[[`, 1), rep(c("install","github"), c(5,2)))
    # asked for, asked for but still needed, needed by others, not of uvr
    other = list()
    expect_message(ez.remove(c("aa","cc","dep","mine")), "other packages need: cc, dep"); expect_equal(ran, list(c("remove","aa","cc"), "sync")); expect_equal(other, list(list("remove","mine")))
    ez.uninstall("aa", lib="l"); expect_equal(other[[2]], list("remove","aa",lib="l"))
})

test_that("ez.findbin finds the first date of a package", {
    if (.Platform$pkgType=="source") skip("no binary packages on this system")
    local_mocked_bindings(available.packages=function(contriburl, ...) {
        have = as.Date(regmatches(contriburl, regexpr("\\d{4}-\\d\\d-\\d\\d", contriburl))) >= as.Date("2024-03-10")
        matrix(if (have) "2.0" else character(), ncol=1, dimnames=list(if (have) "pkg", "Version"))
    }, .package="utils")
    out = printed(r <- ez.findbin("pkg", start="2024-01-01", end="2024-06-01"))
    expect_equal(r$date, "2024-03-10"); expect_equal(r$version, "2.0"); expect_match(out, "2024-03-10", all=FALSE)
    printed(expect_message(expect_null(ez.findbin("pkg", start="2024-01-01", end="2024-02-01")), "no binary of pkg"))
})

test_that("ez.notify sends the message, and only warns when that fails", {
    was = Sys.getenv("BARK_KEY", NA); old = options(ez.bark.command=NULL); on.exit({options(old); if (is.na(was)) Sys.unsetenv("BARK_KEY") else Sys.setenv(BARK_KEY=was)}); Sys.setenv(BARK_KEY="my key")
    local_mocked_bindings(.notify.program=function() NULL)
    sent = NULL; answer = 200
    local_mocked_bindings(new_handle=function(...) {sent <<- list(...); NULL}, handle_setheaders=function(...) NULL, curl_fetch_memory=function(url, handle) {
        force(handle); if (answer==0) stop("no network"); sent$url <<- url; list(status_code=answer, content=charToRaw("no device [my key]"))}, .package="curl")
    expect_true(ez.notify("Job", "done \u00fc \"x\"")); expect_equal(sent$url, "https://api.day.app/push")
    expect_equal(jsonlite::fromJSON(sent$postfields), list(device_key="my key", body="done \u00fc \"x\"", group="R", title="Job"))
    ez.notify("done"); expect_equal(names(jsonlite::fromJSON(sent$postfields)), c("device_key","body","group"))
    answer = 400; expect_warning(expect_false(ez.notify("done")), "Bark answered 400 no device [KEY]", fixed=TRUE)
    answer = 0; expect_warning(expect_false(ez.notify("done")), "no network")
    Sys.unsetenv("BARK_KEY"); expect_warning(expect_false(ez.notify("done")), "no Bark key")
    options(ez.bark.command="echo fromcommand"); expect_equal(ezR:::.bark.key(), "fromcommand"); options(ez.bark.command="nosuchprogram_x"); expect_equal(ezR:::.bark.key(), "")
})

test_that("ez.notify uses the program notify, if it is that of the author", {
    if (ez.getos()=="Windows") skip("no program notify on Windows")
    d = tempfile("bin"); dir.create(d); f = file.path(d,"notify"); out = file.path(d,"out"); was = Sys.getenv("PATH"); on.exit({Sys.setenv(PATH=was); unlink(d,recursive=TRUE)}); Sys.setenv(PATH=paste0(d,":",was))
    program = function(help, status) {writeLines(c("#!/bin/sh",sprintf("[ \"$1\" = --help ] && { echo '%s'; exit 0; }",help),sprintf("printf '%%s|' \"$@\" > '%s'",out),sprintf("[ \"$3\" = - ] && cat >> '%s'",out),sprintf("[ %d = 0 ] || echo 'no key' >&2",status),sprintf("exit %d",status)), f); Sys.chmod(f,"755")}
    program("a push (Bark)", 0); expect_equal(ezR:::.notify.program(), f, ignore_attr=TRUE); sent = function() paste(readLines(out,encoding="UTF-8",warn=FALSE),collapse=" ")
    expect_true(ez.notify("it's $HOME \"done\"")); expect_equal(sent(), "--|it's $HOME \"done\"|"); expect_true(ez.notify("-t","b\u00fc `x`")); expect_equal(sent(), "--|-t|-|b\u00fc `x`")
    program("a push (Bark)", 1); expect_warning(expect_false(ez.notify("done")), "not sent: no key")
    program("another program", 0); expect_null(ezR:::.notify.program())
})

test_that("ez.updateself restarts R only after publishing worked", {
    # publishes only on macOS
    if (ez.getos()!="Windows") {f = tempfile(fileext=".sh"); on.exit(unlink(f)); writeLines("exit 1",f); expect_error(ezR:::.publish(f), "not published"); writeLines("exit 0",f); expect_no_error(ezR:::.publish(f))}
    calls = record("restartSession","rstudioapi"); there = TRUE; local_mocked_bindings(isAvailable=function(...) there, .package="rstudioapi")
    project = NULL; local_mocked_bindings(.uvr.project=function() project); ezR:::.restart.r(); expect_equal(calls$list, list(list("restartSession")))
    project = tempfile(); dir.create(project); toml = function(v) writeLines(c('name = "rho"',sprintf('r_version = "%s"',v)), file.path(project,"uvr.toml"))
    toml(getRversion()); ezR:::.restart.r(); expect_length(calls$list, 2); toml("99.1.0"); expect_match(printed(ezR:::.restart.r()), "R 99.1.0 is installed now"); expect_length(calls$list, 2); unlink(project, recursive=TRUE)
    project = NULL; there = FALSE; expect_match(printed(ezR:::.restart.r()), "Please restart R")
})

test_that("ez.notify saves the key next to the other settings", {
    env = Sys.getenv("R_ENVIRON_USER"); on.exit(Sys.setenv(R_ENVIRON_USER=env))
    was = Sys.getenv("BARK_KEY", NA); f = tempfile(); on.exit({unlink(f); if (is.na(was)) Sys.unsetenv("BARK_KEY") else Sys.setenv(BARK_KEY=was)}, add=TRUE)
    Sys.setenv(R_ENVIRON_USER=f); writeLines(c("A=1","BARK_KEY=old","B=2"), f); printed(ezR:::.save.bark.key("new"))
    expect_equal(readLines(f), c("A=1","B=2","BARK_KEY=new")); expect_equal(Sys.getenv("BARK_KEY"), "new")
})

test_that("ez.setup imports the fonts once", {
    have = character(); runs = 0
    local_mocked_bindings(fonts=function() have, font_import=function(...) {runs <<- runs+1; have <<- c("Arial","Times")}, .package="extrafont")
    # with the R of uvr it also writes settings, which a test must not do
    local_mocked_bindings(.setup.site=function(...) NULL, .setup.rstudio=function(...) FALSE)
    there = FALSE; local_mocked_bindings(.times.there=function() there)
    expect_match(printed(ez.setup()), "2 fonts", all=FALSE); expect_match(printed(ez.setup()), "2 fonts"); expect_equal(runs, 1)
    # Times New Roman was installed later
    there = TRUE; local_mocked_bindings(ez.getos=function() "Linux"); printed(ez.setup()); expect_equal(runs, 2)
    have = RMN; printed(ez.setup()); expect_equal(runs, 2)
})

test_that("ez.setup offers to install Times New Roman on Debian", {
    ran = character(); there = FALSE; known = "  Candidate: 3.8.1"; works = TRUE
    run = function(command, intern=FALSE) {if (intern) return(known); ran <<- c(ran, command); there <<- works}
    setup = function(answer, terminal=TRUE) {ran <<- character(); printed(ezR:::.setup.times(function() there, function(...) answer, run, terminal))}
    for (answer in c("", "n")) {out = setup(answer); expect_match(out, "pdf files use Times", all=FALSE); expect_match(out, "apt-get install ttf-mscorefonts-installer", all=FALSE); expect_length(ran, 0)}
    expect_match(setup("y", terminal=FALSE), "in a terminal", all=FALSE); expect_length(ran, 0)
    known = "  Candidate: (none)"; expect_match(setup("y"), "contrib", all=FALSE); expect_length(ran, 0)
    known = "  Candidate: 3.8.1"; works = FALSE; expect_match(setup("y"), "was not installed", all=FALSE)
    works = TRUE; out = setup("Y "); expect_no_match(out, "not installed"); expect_match(ran, "^(sudo )?apt-get install ttf-mscorefonts-installer$")
    expect_length(setup("y"), 0); expect_length(ran, 0)
})

test_that("plots find Times New Roman, also when no fonts were imported", {
    f = tempfile(); on.exit(unlink(f)); draw = function(device) {device(f); on.exit(dev.off()); print(ez.barplot(iris, "Sepal.Length~Species")); plot(1, main="a", family=RMN)}
    expect_no_warning(draw(png)); expect_no_warning(draw(pdf))
    # not readLines, which on Windows stops at a byte 1A
    bytes = readBin(f, "raw", file.size(f)); expect_true(grepl("/BaseFont /Times", rawToChar(bytes[bytes!=0]), useBytes=TRUE))
    # a font that is registered already stays
    was = pdfFonts()[[RMN]]; expect_silent(ezR:::.onLoad()); expect_identical(pdfFonts()[[RMN]], was)
})

test_that("ez.setup changes only its own lines in the startup file of R", {
    f = tempfile(); on.exit(unlink(f)); mine = c("# mine", "x = 1")
    expect_true(ezR:::.setup.site(f)); block = readLines(f); expect_silent(parse(f)); expect_false(ezR:::.setup.site(f)); expect_equal(readLines(f), block)
    writeLines(c(mine[1], block[1], "old line", block[length(block)], mine[2]), f)
    expect_true(ezR:::.setup.site(f)); expect_equal(readLines(f), c(mine, block))
})

test_that("ez.setup chooses R in RStudio and keeps its other settings", {
    d = tempfile(); on.exit(unlink(d, recursive=TRUE)); f = file.path(d,"RStudio","config.json"); read = function() jsonlite::fromJSON(f, simplifyVector=FALSE)
    was = Sys.getenv("RSTUDIO_WHICH_R", NA); Sys.unsetenv("RSTUDIO_WHICH_R"); on.exit(if (!is.na(was)) Sys.setenv(RSTUDIO_WHICH_R=was), add=TRUE)
    expect_true(ezR:::.setup.rstudio(f, "/r/bin/R", "Darwin")); expect_equal(read()$platform$macos$rExecutablePath, "/r/bin/R"); expect_false(ezR:::.setup.rstudio(f, "/r/bin/R", "Darwin"))
    for (x in c("", "{}", '{"view":{"zoomLevel":1.25,"list":["a"],"none":{},"null":null},"platform":{"windows":{"rBinDir":"C:\\\\R"}}}')) {
        writeLines(x, f); if (x=="") file.create(f)
        ezR:::.setup.rstudio(f, "C:\\uvr\\R.exe", "Windows"); w = read()$platform$windows
        expect_equal(w$rExecutablePath, "C:\\uvr\\R.exe"); expect_false(w$useDefault64BitR); expect_equal(w$rstudioWhichRWhenChosen, "")
    }
    expect_equal(w$rBinDir, "C:\\R"); expect_equal(read()$view, list(zoomLevel=1.25, list=list("a"), none=structure(list(), names=character()), null=NULL)[1:4])
    expect_match(paste(readLines(f), collapse=""), '"null": null')
})

test_that("files are opened with the right program", {
    f = tempfile(fileext=".txt"); writeLines("x", f); on.exit(unlink(f))
    calls = record(c("ez.run",".shell.exec"), "ezR")
    ez.open(f); sedit(f); profile(); rprofile()
    cmds = vapply(calls$list, `[[`, "", 2); expect_length(cmds, 4)
    expect_match(cmds[1], basename(f), fixed=TRUE); expect_match(cmds[2], "[Ss]ubl.*"); expect_match(cmds[2], basename(f), fixed=TRUE); expect_match(cmds[4], ".Rprofile", fixed=TRUE)
    expect_error(ez.open(file.path(tempdir(),"missing.txt")), "File not found")
})

test_that("ez.warn reports R's default as off", {
    old = options(warn=0); on.exit(options(old)); expect_match(printed(ez.warn()), "Off")
    for (w in 0:2) {options(warn=w); expect_equal(ez.warn(print2scr=FALSE), w==2)}
})

test_that("profile with a model is the function of stats", {
    calls = record("ez.run", "ezR"); m = nls(mpg~a+b*wt, mtcars, start=list(a=40,b=-5))
    expect_equal(profile(m, alphamax=.05), stats::profile(m, alphamax=.05)); expect_equal(profile(fitted=m), stats::profile(m)); expect_length(calls$list, 0)
})

# runs in a new folder with files a.txt, b.txt and folders a (a/f.txt), old (old/a.txt)
in_folder = function(code) {
    d = tempfile("d"); dir.create(d); old = setwd(d); on.exit({setwd(old); unlink(d, recursive=TRUE)})
    dir.create("a"); dir.create("old"); writeLines("a", "a.txt"); writeLines("b", "b.txt"); writeLines("f", "a/f.txt"); writeLines("old", "old/a.txt")
    force(code)
}
all_files = function() sort(list.files(recursive=TRUE), method="radix")

test_that("where ez.cp and ez.mv put files and folders", {
    # what, where, which file is there afterwards
    cases = list(
        c("a.txt","new","new/a.txt"), c("a.txt","new.d/","new.d/a.txt"), c("a.txt","new/x.txt","new/x.txt"), c("a.txt","b.txt","b.txt"), c("a.txt","a","a/a.txt"),
        c("a","new","new/f.txt"), c("a","new.d","new.d/f.txt"), c("a","new/","new/a/f.txt"), c("a","old","old/a/f.txt"), c("a","x/y","x/y/f.txt"), c("*.txt","new","new/b.txt"))
    for (x in cases) for (f in list(ez.cp, ez.mv)) in_folder({
        moves = identical(f, ez.mv); f(x[1], x[2]); expect_true(file.exists(x[3]), info=paste(x, collapse=" "))
        expect_equal(length(ez.exists(x[1])) && ez.exists(x[1]), !moves, info=paste(x, collapse=" "))
        if (x[2]=="b.txt") expect_equal(readLines("b.txt"), "a")
    })
    # nothing changes after an error
    bad = list(list("a","b.txt"), list("a","a"), list("a","a/x"), list("a","a/"), list("no.txt","new"), list(c("a.txt","no.txt"),"new"), list(c("a.txt","b.txt"),"all.txt"),
        list(c("a.txt","b.txt"),"b.txt"), list("a.txt","b.txt/"), list(c("a.txt","b.txt"),c("x","y","z")), list(c("a.txt","old/a.txt"),"new"))
    for (x in bad) for (f in list(ez.cp, ez.mv)) in_folder({before = all_files(); expect_error(f(x[[1]], x[[2]]), info=paste(unlist(x), collapse=" ")); expect_equal(all_files(), before)})
    # several, pairs, and nothing to do
    in_folder({ez.cp(c("a.txt","b.txt"), "new"); expect_equal(ez.ls("new",full=FALSE), c("a.txt","b.txt")); ez.mv(c("a.txt","b.txt"), c("x/1.txt","y")); expect_true(all(ez.exists(c("x/1.txt","y/b.txt"))))})
    in_folder({before = all_files(); expect_length(ez.cp("*.zip","new"), 0); expect_length(ez.mv("","new"), 0); expect_equal(all_files(), before); expect_false(dir.exists("new"))})
    in_folder({dir.create("to"); ez.mv("*", "to"); expect_equal(list.files(), "to"); expect_true(file.exists("to/a/f.txt"))})
})

test_that("ez.cp and ez.mv with files that exist", {
    in_folder({ez.cp("a.txt","old"); expect_equal(readLines("old/a.txt"), "a"); ez.cp("b.txt","old/a.txt",overwrite=FALSE); expect_equal(readLines("old/a.txt"), "a")})
    in_folder({expect_error(ez.mv("a.txt","old"), "exists already"); ez.mv("a.txt","old/a.txt"); expect_equal(readLines("old/a.txt"), "a"); expect_false(file.exists("a.txt"))})
    in_folder({expect_error(ez.cp("a.txt","a.txt"), "same file"); expect_equal(readLines("a.txt"), "a"); dir.create("old/a"); expect_error(ez.cp("a","old"), "exists already")})
    in_folder({writeLines("h","a/.hidden"); dir.create("a/sub"); ez.cp("a","new"); expect_equal(list.files("new",all.files=TRUE,no..=TRUE), list.files("a",all.files=TRUE,no..=TRUE))})
    # to another disk, where renaming fails
    in_folder({ezR:::.copy("a","copy"); expect_true(file.exists("copy/f.txt")); expect_error(ezR:::.pairs("a.txt",NA,TRUE))})
})

test_that("ez.rn, ez.mkdir, ez.rm and ez.exists", {
    in_folder({ez.rn("a","z"); expect_true(ez.exists("z/f.txt")); ez.rn("z","old"); expect_true(ez.exists("old/z/f.txt")); ez.rn("a.txt","b.txt"); expect_equal(readLines("b.txt"), "a")})
    in_folder({ez.rn(c("a.txt","b.txt"), c("1.txt","2.txt")); expect_equal(ez.ls(full=FALSE), c("1.txt","2.txt")); ez.rn("a","A"); expect_true("A" %in% list.files())})
    in_folder({before = all_files(); expect_error(ez.rn("a","no/such"), "parent folder"); expect_error(ez.rn("no","x"), "no file or folder"); expect_error(ez.rn(c("a.txt","b.txt"),"x.txt"), "one name")
        expect_error(ez.rn("a.txt","a.txt"), "same name"); expect_equal(all_files(), before)})
    in_folder({ez.mkdir(c("m/n","o")); ez.mkdir("o"); expect_true(all(dir.exists(c("m/n","o")))); expect_error(ez.mkdir("a.txt"), "file has this name")})
    in_folder({writeLines("1","x[1].txt"); writeLines("2","x1.txt"); ez.rm("x[1].txt"); expect_equal(ez.exists(c("x[1].txt","x1.txt","*.txt","*.zip","")), c(FALSE,TRUE,TRUE,FALSE,FALSE))
        ez.rm(c("no.txt","","a","*.txt")); expect_equal(list.files(), "old")})
    # a variable that is not set must not leave "/*"
    expect_equal(ezR:::.expand("$EZR_NOT_SET/*"), "$EZR_NOT_SET/*"); expect_equal(ezR:::.absolute(c("/a/./b/../c/","/")), c("/a/c","/"))
})

test_that("links are removed and moved, not their targets", {
    # Windows needs a special right for links
    if (ez.getos()=="Windows") skip("no links")
    in_folder({ez.lns("a","link"); ez.lns("a.txt","old/l.txt"); expect_true(file.exists("link/f.txt")); expect_length(ez.fls("f.txt"), 1); ez.rm("link"); expect_true(file.exists("a/f.txt"))
        ez.lns("b.txt","a"); expect_true(file.exists("a/b.txt")); expect_error(ez.lns("a.txt","b.txt"), "exists already"); expect_error(ez.lns("no","x"), "no file or folder")
        file.remove("b.txt"); expect_true(ez.exists("a/b.txt")); ez.rm("a/b.txt"); expect_false(ez.exists("a/b.txt"))})
})

test_that("ez.ls, ez.lsd and ez.fls", {
    in_folder({
        writeLines("", ".hid"); writeLines("", "c(1)+.csv"); full = function(...) file.path(ezR:::.absolute("."), ...)
        expect_equal(ez.ls(), full(c("a.txt","b.txt","c(1)+.csv"))); expect_equal(ez.ls("*.txt",full=FALSE), c("a.txt","b.txt")); expect_equal(ez.ls("c(1)+.*",full=FALSE), "c(1)+.csv")
        expect_equal(ez.ls("[!a].t?t",full=FALSE), "b.txt"); expect_equal(ez.ls("*.txt","old"), full("old","a.txt")); expect_equal(ez.ls("old/*.txt"), full("old","a.txt")); expect_equal(ez.ls("old"), full("old","a.txt"))
        expect_equal(ez.ls(regex="^B|csv$",full=FALSE), "c(1)+.csv"); expect_equal(ez.ls(".*",full=FALSE), ".hid"); expect_length(ez.ls(hidden=TRUE), 4); expect_length(ez.ls("*.zip"), 0)
        expect_equal(ez.lsd(), c("a","old")); expect_equal(ez.lsd("o*",full=TRUE), full("old")); expect_equal(ez.fls("a.txt"), full(c("a.txt","old/a.txt")))
        expect_error(ez.ls("old","\\.txt$"), "regex=")
    })
    in_folder({expect_equal(ez.sp(c("x/r.tar.gz",".bashrc","v1.2/a"))[2:3], list(file=c("r.tar",".bashrc","a"), ext=c(".gz","",""))); expect_equal(ez.pr("a/f.txt"), ezR:::.absolute("a")); expect_equal(ez.jp("a","/b/"), "a/b/")})
})

test_that("ez.cf goes to the folder of the file manager", {
    in_folder({
        dir.create("it's"); shown = ezR:::.absolute("it's"); local_mocked_bindings(.front.folder=function() shown)
        expect_match(printed(ez.cf()), "Start working in"); expect_equal(basename(getwd()), "it's"); shown = ""; expect_error(ez.cf(), "No folder is open")
    })
    expect_false(grepl('"', ezR:::.xplorer2, fixed=TRUE))
})

test_that("settings report and change", {
    old = options(debug=NULL, warn=1, repos=c(CRAN="x")); on.exit(options(old))
    expect_match(printed(ez.debug()), "Unset"); ez.debug(1) |> printed(); expect_true(getOption("debug")); expect_match(printed(ez.debug()), "ON"); printed(ez.debug(0)); expect_match(printed(ez.debug()), "OFF")
    printed(ez.warn(1)); expect_equal(getOption("warn"), 2); expect_match(printed(ez.warn()), "On"); printed(ez.warn(0)); expect_equal(getOption("warn"), 1)
    printed(ez.warn(TRUE)); expect_equal(getOption("warn"), 2); printed(ez.warn(FALSE)); expect_equal(getOption("warn"), 1); options(warn=0)
    printed(ez.debug(TRUE)); expect_true(getOption("debug")); printed(ez.debug(FALSE)); expect_false(getOption("debug")); expect_error(ez.debug("on"), "TRUE or FALSE"); expect_error(ez.warn(2), "TRUE or FALSE")
    printed(ez.repo("default")); expect_match(getOption("repos"), "cloud.r-project"); expect_message(ez.repo(), "cloud.r-project")
    printed(ez.repo("pinned")); expect_match(getOption("repos"), "/cran/\\d{4}-\\d\\d-\\d\\d$")
})

test_that("ez.retry runs the code again when is.error finds the result bad", {
    n = 0; expect_equal(suppressMessages(ez.retry({n = n+1; n}, pause=0, is.error=function(x) x<3)), 3); expect_equal(n, 3)
    outer = function(x) suppressMessages(ez.retry({n <<- n+1; if (n<x) stop("no", call.=FALSE); n}, pause=0)); n = 0; expect_equal(outer(3), 3)
    m = 0; expect_equal(suppressMessages(ez.retry(quote({m = m+1; m}), pause=0, is.error=function(x) x<2)), 2)
})

test_that("ez.retry gives up after the last attempt", {
    n = 0; expect_error(suppressMessages(ez.retry({n <<- n+1; stop("no")}, times=3, pause=0)), "too many retries")
    expect_message(expect_error(ez.retry(stop("why"), times=2, pause=.01, print2scr=TRUE), "why"), "attempt 1/2")
})
