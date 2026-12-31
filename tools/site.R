# Make the website of Rez: README, guide, news, and the help of all functions with their plots. GitHub runs it after every push (site.yml).
# Usage: Rscript tools/site.R FOLDER    (needs pkgdown and an installed Rez)

url = "https://superkeyor.github.io/Rez"
root = normalizePath(file.path(dirname(sub("^--file=", "", grep("^--file=", commandArgs(), value=TRUE)[1])), ".."))
folder = commandArgs(TRUE)
if (length(folder)!=1) stop("Usage: Rscript tools/site.R FOLDER")
dir.create(folder, recursive=TRUE, showWarnings=FALSE); folder = normalizePath(folder)

# the functions are listed by the file they are in: the start of its name is the area, its first line the title
areas = c(guide="Help", io="Read and save", frame="Data frames", label="Labels", basic="Values", stats="Statistics", plot="Plots", os="Files and computer")
pages = list.files(file.path(root,"man"), "\\.Rd$", full.names=TRUE)
pages = lapply(pages, function(f) {
    rd = readLines(f, encoding="UTF-8", warn=FALSE)
    if (any(rd=="\\keyword{internal}")) return(NULL)
    data.frame(name=sub("\\\\name\\{(.*)\\}", "\\1", grep("^\\\\name\\{",rd,value=TRUE)), file=basename(sub(".* in ", "", grep("^% Please edit",rd,value=TRUE)[1])))
})
pages = do.call(rbind, pages)
pages$area = sub("[-.].*", "", pages$file)
if (!all(pages$area %in% names(areas))) stop("tools/site.R, areas: no title for ", toString(setdiff(pages$area,names(areas))))
reference = list()
for (area in names(areas)) {
    reference = c(reference, list(list(title=areas[[area]])))
    for (file in unique(pages$file[pages$area==area])) {
        about = sub("^# *", "", readLines(file.path(root,"R",file), 1, encoding="UTF-8"))
        about = paste0(toupper(substr(about,1,1)), substring(about,2))
        if (file %in% c("os.R","os-setup.R")) about = paste(about, "(not in the version for CRAN)")
        # a name like %!in% needs the quotes
        reference = c(reference, list(list(subtitle=about, contents=sprintf("`%s`", pages$name[pages$file==file]))))
    }
}

# only what the website shows, with the settings of pkgdown made above
copy = file.path(tempfile("site"), "Rez"); dir.create(copy, recursive=TRUE)
file.copy(file.path(root,c("DESCRIPTION","NAMESPACE","README.md","NEWS.md","R","man","inst","vignettes")), copy, recursive=TRUE)
yaml::write_yaml(list(url=url, template=list(bootstrap=5), reference=reference), file.path(copy,"_pkgdown.yml"))
pkgdown::build_site_github_pages(copy, dest_dir=folder, install=FALSE, new_process=FALSE)

# links of the README to files of the repository work on GitHub only
home = file.path(folder,"index.html"); page = readLines(home, encoding="UTF-8", warn=FALSE)
links = unique(unlist(regmatches(page, gregexpr('(?<=href=")[^":#]+(?=")', page, perl=TRUE))))
for (link in links) {
    file = sub("\\.html$", ".md", link)
    if (!file.exists(file.path(folder,link)) && file.exists(file.path(root,file)))
        page = gsub(sprintf('href="%s"',link), sprintf('href="https://github.com/superkeyor/Rez/blob/master/%s"',file), page, fixed=TRUE)
}
writeLines(page, home, useBytes=TRUE)
