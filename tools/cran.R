# Make the version of Rez for CRAN: Rez without the tools for this computer.
# Usage: Rscript tools/cran.R FOLDER    (makes FOLDER/Rez new, see tools/cran.sh)

# not in it, because CRAN does not allow what they do
tools = c("os.R", "os-setup.R")

root = normalizePath(file.path(dirname(sub("^--file=", "", grep("^--file=", commandArgs(), value=TRUE)[1])), ".."))
folder = commandArgs(TRUE)
if (length(folder)!=1) stop("Usage: Rscript tools/cran.R FOLDER")
folder = file.path(folder, "Rez")
unlink(folder, recursive=TRUE); dir.create(file.path(folder,"R"), recursive=TRUE); dir.create(file.path(folder,"inst"))

read = function(...) readLines(file.path(root,...), encoding="UTF-8", warn=FALSE)
write = function(lines, ...) writeLines(lines, file.path(folder,...), useBytes=TRUE)

files = list.files(file.path(root,"R"), "\\.R$")
if (!all(tools %in% files)) stop("no longer in R/: ", toString(setdiff(tools,files)))
# CRAN does not allow saving in the current folder by default. So an argument like path="RData.xlsx" loses the name of the file here:
# it becomes path=NULL if the function checks is.null(path), else it has no default
files.like = "\\.(csv|tsv|txt|log|md|html?|json|xml|xlsx?|docx?|pptx?|rds|rda|rdata|parquet|feather|sav|mat|pdf|png|jpe?g|tiff?|gif|svg|eps)$"
no.names = function(code, f) {
    for (call in as.list(parse(text=code, keep.source=TRUE))) {
        if (!is.call(call) || !identical(call[[1]],quote(`=`)) || !is.call(call[[3]]) || !identical(call[[3]][[1]],quote(`function`))) next
        args = as.list(call[[3]][[2]])
        for (arg in names(Filter(function(v) is.character(v) && grepl(files.like,v,ignore.case=TRUE), args))) {
            null = if (any(grepl(sprintf("is.null(%s)",arg), deparse(call[[3]][[3]]), fixed=TRUE))) "=NULL" else ""
            old = sprintf("\\b%s *= *([\"'])%s\\1", gsub(".","\\.",arg,fixed=TRUE), gsub(".","\\.",args[[arg]],fixed=TRUE))
            # the first one from the start of the function is the one between its ()
            start = which(startsWith(code, paste0(deparse(call[[2]])," = function(")))
            at = start + grep(old, code[start:length(code)], perl=TRUE)[1] - 1
            if (length(at)!=1 || is.na(at)) stop(f, ": cannot take the name of the file out of ", deparse(call[[2]]))
            code[at] = sub(old, paste0(arg,null), code[at], perl=TRUE)
            cat(sprintf("%s: %s=\"%s\" -> %s%s\n", deparse(call[[2]]), arg, args[[arg]], arg, null))
        }
    }
    code
}
for (f in setdiff(files,tools)) write(no.names(read("R",f),f), "R", f)

# the guide without the points about functions that are left out
gone = unlist(lapply(tools, function(f) sub(" = .*", "", grep("^ez\\.[a-z0-9]+ = ", read("R",f), value=TRUE))))
guide = read("inst","guide.md")
about = vapply(regmatches(guide, gregexpr("\\bez\\.[a-z0-9]+",guide)), function(found) any(found %in% gone), NA)
if (any(about & !startsWith(guide,"- "))) stop("inst/guide.md: only whole points (-) can be left out: ", paste(guide[about & !startsWith(guide,"- ")],collapse="\n"))
write(guide[!about], "inst", "guide.md")
# shows the guide
dir.create(file.path(folder,"vignettes")); write(read("vignettes","Rez.Rmd"), "vignettes", "Rez.Rmd")

# only the packages that are still used
desc = read.dcf(file.path(root,"DESCRIPTION"))
code = unlist(lapply(setdiff(files,tools), function(f) sub("^\\s*#(?!').*", "", read("R",f), perl=TRUE)))
imports = trimws(strsplit(desc[,"Imports"],",")[[1]])
used = vapply(sub("[^A-Za-z0-9.].*","",imports), function(p) any(grepl(paste0("(\\b",p,"::|@import(From)? ",p,"\\b)"),code)), NA)
cat("packages that it does not need: ", toString(imports[!used]), "\n", sep="")
desc[,"Imports"] = paste0("\n    ", paste(imports[used],collapse=",\n    "))
# there are no tests in it, only the vignette needs more
desc[,"Suggests"] = "knitr, rmarkdown"
fields = c("Package","Type","Title","Version","Authors@R","Description","License","Encoding","URL","Depends","Imports","Suggests","VignetteBuilder")
write.dcf(cbind(desc[,fields,drop=FALSE], BugReports="https://github.com/superkeyor/Rez/issues"), file.path(folder,"DESCRIPTION"), keep.white=c("Description","Imports","Authors@R"))
cat(folder, "\n")
