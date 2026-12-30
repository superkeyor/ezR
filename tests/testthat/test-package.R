# Checks of the code itself. They cover every function, also those without a behaviour case, and name what an
# upgraded package removed or renamed and where Rez uses it.

ns = asNamespace("Rez")
funs = Filter(is.function, mget(ls(ns, all.names=TRUE), ns))

# every pkg::name(args) in a function, and pkg::name in the code it generates as strings
refs = function(f) {
    out = list()
    add = function(pkg, name, args=character()) out[[length(out)+1]] <<- list(pkg=pkg, name=name, args=args)
    is_ref = function(e) is.call(e) && is.name(e[[1]]) && as.character(e[[1]]) %in% c("::", ":::")
    walk = function(e) {
        if (is_ref(e)) return(add(as.character(e[[2]]), as.character(e[[3]])))
        if (is.call(e) && is_ref(e[[1]])) add(as.character(e[[1]][[2]]), as.character(e[[1]][[3]]), setdiff(names(e), ""))
        if (is.character(e)) {
            m = unlist(regmatches(e, gregexpr("\\b[A-Za-z][A-Za-z0-9.]*:::?[A-Za-z0-9._]+", e)))
            for (r in strsplit(m, ":::?")) add(r[1], r[2])
        }
        if (is.call(e) || is.pairlist(e)) {
            e = as.list(e)
            # x[1,] and arguments without default hold an empty name, which cannot be passed on
            for (i in seq_along(e)) if (!identical(e[[i]], quote(expr=))) walk(e[[i]])
        }
    }
    walk(formals(f)); walk(body(f))
    out
}

test_that("everything Rez calls in other packages exists, is not deprecated and accepts the arguments", {
    problems = character()
    for (n in names(funs)) for (r in refs(funs[[n]])) {
        what = sprintf("%s() uses %s::%s", n, r$pkg, r$name)
        if (!requireNamespace(r$pkg, quietly=TRUE)) {problems = c(problems, paste(what, "- package not installed")); next}
        env = asNamespace(r$pkg)
        if (!exists(r$name, env)) {problems = c(problems, paste(what, "- does not exist")); next}
        if (!is.function(get(r$name, env))) next    # data
        # still there, but only to say that it is deprecated as a whole
        src = paste(deparse(body(get(r$name, env))), collapse=" ")
        if (grepl(sprintf("(deprecate_[a-z]+\\([^)]*\"%s\\(\\)\"|\\.Deprecated\\(|[Dd]efunct\\()", gsub(".", "\\.", r$name, fixed=TRUE)), src))
            problems = c(problems, paste(what, "- deprecated"))
        f = args(get(r$name, env)); known = names(formals(f))
        bad = if (is.function(f) && !"..." %in% known) r$args[is.na(pmatch(r$args, known))]
        if (length(bad)) problems = c(problems, paste(what, "- unknown argument", toString(bad)))
    }
    expect_equal(unique(problems), character())
})

test_that("every package Rez calls is installed with it", {
    declared = sub("[^A-Za-z0-9.].*", "", trimws(strsplit(utils::packageDescription("Rez")$Imports, ",")[[1]]))
    called = unique(unlist(lapply(funs, function(f) vapply(refs(f), `[[`, "", "pkg"))))
    expect_equal(setdiff(called, c(declared, "Rez", rownames(installed.packages(priority="base")))), character())
})

test_that("no function uses an undefined name", {
    found = character()
    codetools::checkUsageEnv(ns, all=FALSE, suppressLocal=TRUE, suppressUndefined=utils::globalVariables(package="Rez"),
        report=function(x) found <<- c(found, trimws(x)))
    found = grep("no visible", found, value=TRUE)
    expect_equal(found, character())
})

test_that("no function is a copy of one from another package", {
    # f = pkg::g stores the code of g when Rez is installed, which breaks once pkg is upgraded: f = function(...) pkg::g(...)
    foreign = Filter(function(f) !is.null(environment(f)) && isNamespace(environment(f)) && !identical(environment(f), ns), funs)
    expect_equal(names(foreign), character())
})

test_that("every exported function has a test", {
    files = setdiff(list.files(".", "^(test|helper)-.*\\.R$"), "test-package.R")
    # also in the code that run_r() gets as strings. A string that is just a name does not count
    in_string = function(e) {
        if (is.character(e)) {p = tryCatch(parse(text=e), error=function(e) NULL); return(unlist(lapply(Filter(is.call, as.list(p)), all.names)))}
        if (is.recursive(e)) unlist(lapply(as.list(e), function(x) if (!identical(x, quote(expr=))) in_string(x)))
    }
    called = unique(unlist(lapply(files, function(f) {code = parse(f, keep.source=FALSE); c(all.names(code), in_string(code))})))
    # second names (ez.fp = ez.fullpath) hold the same function
    is_tested = function(n) any(vapply(intersect(called, names(funs)), function(t) identical(funs[[t]], funs[[n]]), NA))
    exported = intersect(getNamespaceExports("Rez"), names(funs))
    expect_equal(sort(exported[!vapply(exported, is_tested, NA)]), character())
})

test_that("the help is complete: every function, every argument, and examples that are R code", {
    lib = dirname(getNamespaceInfo("Rez","path"))
    expect_equal(capture.output(print(tools::undoc(package="Rez", lib.loc=lib))), character())
    expect_equal(capture.output(print(tools::checkDocFiles(package="Rez", lib.loc=lib))), character())
    wrong = character()
    for (page in tools::Rd_db("Rez", lib.loc=lib)) {
        file = tempfile(); tools::Rd2ex(page, file)
        if (file.exists(file)) tryCatch(parse(file, encoding="UTF-8"), error=function(e) wrong <<- c(wrong, conditionMessage(e)))
    }
    expect_equal(wrong, character())
})

test_that("the same argument has the same name everywhere", {
    # not those with a dot, which the recorded code of plots calls
    args = lapply(funs[grep("^\\.", intersect(getNamespaceExports("Rez"), names(funs)), invert=TRUE, value=TRUE)], function(f) names(formals(f)))
    used = function(names) sort(unique(unlist(lapply(args, intersect, names))))
    # other names for x, df, col, pattern, replacement, ignore.case, path, package, fun, code, cor.method, digits, xangle, line.width, line.style, print2scr
    expect_equal(used(c("s","v","a","string","column","columns","pat","expression","repstr","ignorecase","icase","file","filename","filepath","func","FUN",
        "corr.type","decimals","angle","lwd","line.size","linetype","fontsize","verbose","pkg","pkgs")), character())
    # data is what a save function writes, everywhere else it is df or x
    expect_match(names(args)[vapply(args, function(a) "data" %in% a, NA)], "^ez\\.(save|write)")
    # lower case with dots, except names that are handed on to another package under the same name
    own = unique(unlist(args)); passed.on = c("stringsAsFactors","detectDates","addCoef.col","map_signif_level","y_position","margin_top","step_increase","extend_line","tip_length","reportF")
    expect_equal(setdiff(own[own != tolower(own) | grepl("_", own)], passed.on), character())
})

test_that("all files are written in the same style", {
    files = list.files("../../R", "\\.R$", full.names=TRUE); if (!length(files)) skip("no source files here")
    tags = c("title","name","description","details","param","inheritParams","return","note","examples","seealso","eval","references","source","author","concept","family","keywords","rdname","import","importFrom","export")
    problems = character()
    for (f in files) {
        L = readLines(f, encoding="UTF-8"); add = function(lines, what) if (length(lines)) problems <<- c(problems, sprintf("%s:%d %s", basename(f), lines, what))
        add(grep("\t|\\s$", L), "tab, or space at the end")
        if (!grepl("^#", L[1])) add(1, "no comment on what the file is for")
        d = utils::getParseData(parse(f, keep.source=TRUE, encoding="UTF-8")); term = d[d$terminal,]
        before = c("", term$text[-nrow(term)])
        add(term$line1[term$token=="SYMBOL" & term$text %in% c("T","F") & !before %in% c("$","@")], "TRUE/FALSE, not T/F")
        # x <- value within a call, eg f(x <- 1), has no other way to write it
        up = function(id) d$parent[match(id, d$id)]; block = up(d$id[d$token=="'{'"])
        assign = d[d$token=="LEFT_ASSIGN" & d$text=="<-",]; add(assign$line1[up(assign$parent) %in% c(0,NA,block)], "= , not <-")
        # comments of the help: blocks of lines with #'
        doc = grepl("^#'", L); start = which(doc & !c(FALSE, doc[-length(doc)]))
        for (s in start) {
            e = s; while (e<length(L) && doc[e+1]) e = e+1
            block = sub("^#' ?", "", L[s:e]); tag = sub("^@(\\w+).*", "\\1", grep("^@\\w+", block, value=TRUE)); place = match(tag, tags)
            if (anyNA(place) || is.unsorted(place)) add(s, paste("order of the tags:", toString(unique(tag))))
            if (paste("@description", block[1]) %in% block) add(s, "description repeats the title")
            if (grepl("^@return returns? ", paste(grep("^@return", block, value=TRUE), collapse=" "))) add(s, "@return returns")
        }
    }
    expect_equal(problems, character())
})

test_that("the analysis does not use the tools for this computer, which tools/cran.sh leaves out", {
    files = list.files("../../R", "\\.R$", full.names=TRUE); if (!length(files)) skip("no source files here")
    tools = basename(files) %in% c("os.R","os-setup.R")
    data = lapply(files, function(f) utils::getParseData(parse(f, keep.source=TRUE, encoding="UTF-8")))
    own = unlist(lapply(files[tools], function(f) vapply(Filter(is.call, as.list(parse(f, encoding="UTF-8"))), function(e) as.character(e[[2]])[1], "")))
    used = unlist(lapply(which(!tools), function(i) {
        code = intersect(own, data[[i]]$text[data[[i]]$token %in% c("SYMBOL_FUNCTION_CALL","SYMBOL")])
        help = regmatches(line <- grep("^#'", readLines(files[i], encoding="UTF-8"), value=TRUE), gregexpr("\\bez\\.[a-z0-9]+", line))
        found = union(code, intersect(own, unlist(help))); if (length(found)) paste(basename(files[i]), found)
    }))
    expect_equal(used, NULL)
})
