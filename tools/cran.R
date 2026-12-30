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
for (f in setdiff(files,tools)) write(read("R",f), "R", f)

# the guide without the points about functions that are left out
gone = unlist(lapply(tools, function(f) sub(" = .*", "", grep("^ez\\.[a-z0-9]+ = ", read("R",f), value=TRUE))))
guide = read("inst","guide.md")
about = vapply(regmatches(guide, gregexpr("\\bez\\.[a-z0-9]+",guide)), function(found) any(found %in% gone), NA)
if (any(about & !startsWith(guide,"- "))) stop("inst/guide.md: only whole points (-) can be left out: ", paste(guide[about & !startsWith(guide,"- ")],collapse="\n"))
write(guide[!about], "inst", "guide.md")

# only the packages that are still used
desc = read.dcf(file.path(root,"DESCRIPTION"))
code = unlist(lapply(setdiff(files,tools), function(f) sub("^\\s*#(?!').*", "", read("R",f), perl=TRUE)))
imports = trimws(strsplit(desc[,"Imports"],",")[[1]])
used = vapply(sub("[^A-Za-z0-9.].*","",imports), function(p) any(grepl(paste0("(\\b",p,"::|@import(From)? ",p,"\\b)"),code)), NA)
cat("packages that it does not need: ", toString(imports[!used]), "\n", sep="")
desc[,"Imports"] = paste0("\n    ", paste(imports[used],collapse=",\n    "))
fields = c("Package","Type","Title","Version","Authors@R","Description","License","Encoding","URL","Depends","Imports")
write.dcf(cbind(desc[,fields,drop=FALSE], BugReports="https://github.com/superkeyor/Rez/issues"), file.path(folder,"DESCRIPTION"), keep.white=c("Description","Imports","Authors@R"))
cat(folder, "\n")
