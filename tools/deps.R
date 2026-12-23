# Install ezR's dependencies at the versions in the pinned CRAN snapshot (DESCRIPTION: Config/ezR/cran-snapshot).
# Only packages whose installed version differs are touched, so a second run changes nothing.
# Usage: Rscript tools/deps.R [--check]    (--check only reports, exit 1 if anything differs)

args = commandArgs(TRUE)
root = normalizePath(file.path(dirname(sub("^--file=", "", grep("^--file=", commandArgs(), value=TRUE)[1])), ".."))
desc = read.dcf(file.path(root, "DESCRIPTION"))[1,]
# on Linux the same snapshot comes compiled as "source" packages, for any distribution with glibc 2.28 or later
linux = Sys.info()[["sysname"]] == "Linux"
repo = paste0("https://packagemanager.posit.co/cran/", if (linux) "__linux__/manylinux_2_28/", desc[["Config/ezR/cran-snapshot"]])
# the server sends compiled packages only to an R that tells its version and processor
if (linux) options(HTTPUserAgent=sprintf("R/%s R (%s)", getRversion(), paste(getRversion(), R.version$platform, R.version$arch, R.version$os)))
options(repos=c(CRAN=repo), timeout=600, install.packages.compile.from.source="never")
if (as.character(getRversion()) != desc[["Config/ezR/r-version"]])
    message("note: R ", getRversion(), " is running, ezR is pinned to R ", desc[["Config/ezR/r-version"]])

fields = unlist(strsplit(desc[c("Imports","Suggests")], ","))
direct = trimws(sub("\\(.*", "", fields))
base = rownames(installed.packages(priority="base"))
# binaries only: a snapshot that has a version just as source is not usable on every machine
type = if (.Platform$pkgType == "source") "source" else "binary"
avail = available.packages(type=type)
want = setdiff(union(direct, unlist(tools::package_dependencies(direct, avail, recursive=TRUE))), base)
missing = setdiff(want, rownames(avail))
if (length(missing)) stop("NOT IN SNAPSHOT ", repo, ", replace it where ezR uses it: ", toString(missing))

outdated = function() {
    have = installed.packages(noCache=TRUE)[,"Version"]
    want[is.na(have[want]) | have[want] != avail[want,"Version"]]
}
todo = outdated()
cat(sprintf("%s: %d packages, %d to install\n", repo, length(want), length(todo)))
# what changed is where to look when a test fails afterwards
have = installed.packages(noCache=TRUE)[,"Version"]
if (length(todo)) cat(sprintf("    %s %s -> %s\n", todo, ifelse(is.na(have[todo]), "(none)", have[todo]), avail[todo,"Version"]), sep="")
if ("--check" %in% args) {
    quit(status=as.integer(length(todo) > 0))
}
if (length(todo)) {
    install.packages(todo, type=type, dependencies=FALSE, quiet=TRUE, Ncpus=4)
    left = outdated()
    if (length(left)) stop("failed to install: ", toString(left))
}
cat("dependencies match the snapshot\n")
