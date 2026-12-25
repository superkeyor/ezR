test_cases(list(
    paths = function() list(ez.joinpath("a","b/","c"), ez.splitpath("/x/y/z.tar.gz"), ez.parentdir("/x/y")),
    files = function() {
        d = tempfile(); dir.create(d); on.exit(unlink(d, recursive=TRUE)); j = function(...) file.path(d, ...)
        ez.mkdir(j("s1","s2")); writeLines("hi", j("f.txt"))
        ez.cp(j("f.txt"), j("s1")); ez.cp(j("f.txt"), j("new","g.txt")); ez.mv(j("new","g.txt"), j("s1","s2")); ez.rn(j("f.txt"), j("h.txt")); ez.cp(j("s1"), j("copy"))
        before = sort(list.files(d, recursive=TRUE)); ls = ez.ls(d, full=FALSE); dirs = sort(ez.lsd(d)); n = length(ez.fls(d)); ez.rm(j("s1"))
        list(before, ls, dirs, n, sort(list.files(d, recursive=TRUE)))
    },
    eval = function() {z = 4; list(ez.eval("z+1"), ez.esp("{z}*2"), ez.sprintf("v={z}"), printed(ez.pprint("hey","red")))},
    retry = function() {e = new.env(); e$n = 0; suppressMessages(ez.retry({e$n = e$n+1; if (e$n<3) stop("no", call.=FALSE) else e$n}, pause=0))},
    env = function() {old = options(repos=c(CRAN="x"), debug=TRUE, warn=1); on.exit(options(old)); list(printed(ez.repo("2024-01-15")), unname(getOption("repos")), printed(ez.debug(0)), getOption("debug"), printed(ez.warn(1)), getOption("warn"))}
))

test_that("paths, folders and system information", {
    d = normalizePath(tempfile("d"), mustWork=FALSE); dir.create(d); d = normalizePath(d); old = ez.cwd(); on.exit({ez.cd(old); unlink(d, recursive=TRUE)})
    ez.cd(d); expect_equal(normalizePath(ez.pwd()), d); expect_equal(normalizePath(getwd()), d)
    writeLines("x", "a.txt"); expect_equal(ez.abspath("a.txt"), normalizePath("a.txt")); expect_true(ez.exists("a.txt")); expect_false(ez.exists("b.txt"))
    Sys.setenv(EZR_TEST=d); on.exit(Sys.unsetenv("EZR_TEST"), add=TRUE)
    expect_equal(ez.fullpath("$EZR_TEST/a.txt"), file.path(d,"a.txt") |> normalizePath()); expect_equal(ez.fp("%EZR_TEST%/*.txt"), file.path(d,"a.txt") |> normalizePath())
    # Windows needs a special right for links
    if (ez.getos()!="Windows") {ez.lns("a.txt","link.txt"); expect_equal(readLines("link.txt"), "x")}
    expect_equal(ez.getos(), c(Darwin="Darwin",Windows="Windows",Linux="Linux")[[Sys.info()[["sysname"]]]])
    expect_equal(ez.path(), search()); expect_equal(ez.which("lm"), find("lm")); expect_s3_class(ez.whos(), "sessionInfo")
    expect_message(ez.env(), .libPaths()[1], fixed=TRUE); expect_error(ez.error("bad thing"), "bad thing")
    expect_equal(ez.execute(paste(shQuote(file.path(R.home("bin"),"Rscript")), "-e 1+1"), intern=TRUE), "[1] 2")
    expect_match(printed(ez.ver("tools")), "file_ext", all=FALSE); out = printed(suppressMessages(ez.ver())); expect_match(out, "ggplot2", all=FALSE)
})

test_that("the folder of the running script", {
    d = tempfile("s"); dir.create(d); d = normalizePath(d); on.exit(unlink(d, recursive=TRUE)); writeLines("cat('shared here\\n')", file.path(d,"shared.R"))
    out = run_r("cat(ez.csf(),'\\n'); cat(ez.csd(),'\\n'); ez.cg(); cat(getwd(),'\\n')", dir=d)
    expect_equal(normalizePath(out[1:2]), c(file.path(d,"script.R") |> normalizePath(), d)); expect_equal(out[3], "shared here"); expect_equal(normalizePath(out[4]), d)
    # source()d in the console, and no script at all
    s = file.path(d,"sourced.R"); writeLines("cat(basename(ez.csf()),'\\n')", s)
    expect_equal(run_r(sprintf("source('%s')", gsub("\\","/",s,fixed=TRUE)), script=FALSE), "sourced.R")
    expect_equal(run_r("cat(ez.csf()=='', ez.csd()==getwd(), '\\n')", script=FALSE), "TRUE TRUE")
})

test_that("exit, ez.clear, ez.unload and ez.pause", {
    expect_equal(run_r("cat('before\\n'); exit(); cat('after\\n')"), "before")
    expect_equal(tail(run_r("a = 1; b = 2; ez.clear('a'); cat(ls(),'\\n'); ez.clear(2); cat(length(ls()),'\\n')"), 2), c("b","0"))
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
    out = run_r("testthat::with_mocked_bindings(ez.updateself(force=TRUE), install_github=function(repo, ...) cat('RES', repo, '\\n'), .package='remotes')")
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

test_that("ez.find.bin finds the first date of a package", {
    if (.Platform$pkgType=="source") skip("no binary packages on this system")
    local_mocked_bindings(available.packages=function(contriburl, ...) {
        have = as.Date(regmatches(contriburl, regexpr("\\d{4}-\\d\\d-\\d\\d", contriburl))) >= as.Date("2024-03-10")
        matrix(if (have) "2.0" else character(), ncol=1, dimnames=list(if (have) "pkg", "Version"))
    }, .package="utils")
    out = printed(r <- ez.find.bin("pkg", start="2024-01-01", end="2024-06-01"))
    expect_equal(r$date, "2024-03-10"); expect_equal(r$version, "2.0"); expect_match(out, "2024-03-10", all=FALSE)
    printed(expect_message(expect_null(ez.find.bin("pkg", start="2024-01-01", end="2024-02-01")), "no binary of pkg"))
})

test_that("ez.notify sends the message, and only warns when that fails", {
    was = Sys.getenv("BARK_KEY", NA); old = options(ez.bark.command=NULL); on.exit({options(old); if (is.na(was)) Sys.unsetenv("BARK_KEY") else Sys.setenv(BARK_KEY=was)}); Sys.setenv(BARK_KEY="my key")
    sent = NULL; answer = 200
    local_mocked_bindings(new_handle=function(...) {sent <<- list(...); NULL}, handle_setheaders=function(...) NULL, curl_fetch_memory=function(url, handle) {
        force(handle); if (answer==0) stop("no network"); sent$url <<- url; list(status_code=answer, content=charToRaw("no device [my key]"))}, .package="curl")
    expect_true(ez.notify("done \u00fc \"x\"", title="Job")); expect_equal(sent$url, "https://api.day.app/push")
    expect_equal(jsonlite::fromJSON(sent$postfields), list(device_key="my key", body="done \u00fc \"x\"", group="R", title="Job"))
    ez.notify("done"); expect_equal(names(jsonlite::fromJSON(sent$postfields)), c("device_key","body","group"))
    answer = 400; expect_warning(expect_false(ez.notify("done")), "Bark answered 400 no device [KEY]", fixed=TRUE)
    answer = 0; expect_warning(expect_false(ez.notify("done")), "no network")
    Sys.unsetenv("BARK_KEY"); expect_warning(expect_false(ez.notify("done")), "no Bark key")
    options(ez.bark.command="echo fromcommand"); expect_equal(ezR:::.bark.key(), "fromcommand"); options(ez.bark.command="nosuchprogram_x"); expect_equal(ezR:::.bark.key(), "")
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
    expect_match(printed(ez.setup()), "2 fonts", all=FALSE); expect_match(printed(ez.setup()), "2 fonts"); expect_equal(runs, 1)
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
    calls = record(c("ez.execute",".shell.exec"), "ezR")
    ez.open(f); sedit(f); profile(); rprofile()
    cmds = vapply(calls$list, `[[`, "", 2); expect_length(cmds, 4)
    expect_match(cmds[1], basename(f), fixed=TRUE); expect_match(cmds[2], "[Ss]ubl.*"); expect_match(cmds[2], basename(f), fixed=TRUE); expect_match(cmds[4], ".Rprofile", fixed=TRUE)
    expect_error(ez.open(file.path(tempdir(),"missing.txt")), "File not found")
})

test_that("ez.warn reports R's default as off", {
    old = options(warn=0); on.exit(options(old)); expect_match(printed(ez.warn()), "Off")
})

test_that("moving, copying and renaming folders", {
    d = tempfile("d"); dir.create(d); on.exit(unlink(d, recursive=TRUE)); j = function(...) file.path(d,...); has = function(...) file.exists(j(...))
    dir.create(j("a")); writeLines("1", j("a","f.txt")); dir.create(j("b"))
    ez.cp(j("a"), j("b")); expect_true(has("b","a","f.txt")); ez.cp(j("a","f.txt"), j("new")); expect_true(has("new","f.txt"))
    ez.rn(j("new"), j("newer")); expect_true(has("newer","f.txt")); expect_false(has("new")); ez.rn(j("newer"), j("b")); expect_true(has("b","newer","f.txt"))
    ez.mv(j("a","f.txt"), j("x","y","g.txt")); expect_true(has("x","y","g.txt")); expect_false(has("a","f.txt")); ez.mv(j("x"), j("z")); expect_true(has("z","x","y","g.txt"))
    expect_error(ez.rn(j("b"), j("no","such")), "parent folder")
    expect_equal(sort(basename(ez.lsd(d,full=TRUE))), c("a","b","z")); expect_equal(basename(ez.ls(j("b","newer"))), "f.txt"); expect_true(all(file.exists(ez.lsd(d,full=TRUE))))
})

test_that("settings report and change", {
    old = options(debug=NULL, warn=1, repos=c(CRAN="x")); on.exit(options(old))
    expect_match(printed(ez.debug()), "Unset"); ez.debug(1) |> printed(); expect_true(getOption("debug")); expect_match(printed(ez.debug()), "ON"); printed(ez.debug(0)); expect_match(printed(ez.debug()), "OFF")
    printed(ez.warn(1)); expect_equal(getOption("warn"), 2); expect_match(printed(ez.warn()), "On"); printed(ez.warn(0)); expect_equal(getOption("warn"), 1); options(warn=0)
    printed(ez.repo("default")); expect_match(getOption("repos"), "cloud.r-project"); expect_message(ez.repo(), "cloud.r-project")
    printed(ez.repo("pinned")); expect_match(getOption("repos"), "/cran/\\d{4}-\\d\\d-\\d\\d$")
})

test_that("ez.retry gives up after the last attempt", {
    n = 0; expect_error(suppressMessages(ez.retry({n <<- n+1; stop("no")}, times=3, pause=0)), "too many retries")
    expect_message(expect_error(ez.retry(stop("why"), times=2, pause=.01, print2scr=TRUE), "why"), "attempt 1/2")
})
