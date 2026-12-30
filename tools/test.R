# Install Rez from this tree into a temporary library and run its tests, in parallel (tests/testthat).
# The user's library is not touched. The result of every case is left in results/ next to the package.
# Usage: Rscript tools/test.R [FILTER]    (exit 1 if a test fails, FILTER: only test files with this in their name)

root = normalizePath(file.path(dirname(sub("^--file=", "", grep("^--file=", commandArgs(), value=TRUE)[1])), ".."), "/")
results = Sys.getenv("REZ_RESULTS", file.path(dirname(root), "Rez-results"))
unlink(results, recursive=TRUE); dir.create(results)
lib = tempfile("lib"); dir.create(lib)
# through the environment, so that the parallel test processes see them as well
Sys.setenv(REZ_RESULTS=normalizePath(results, "/"), R_LIBS=paste(c(lib, .libPaths()), collapse=.Platform$path.sep), TESTTHAT_CPUS=4)
.libPaths(c(lib, .libPaths()))

# the timer thread of cli crashes R at exit when Windows on ARM emulates x64 (cli 3.6.6), which fails any install
if (grepl("ARM", Sys.getenv("PROCESSOR_IDENTIFIER"))) Sys.setenv(CLI_NO_THREAD="true")

log = suppressWarnings(system2(file.path(R.home("bin"), "R"), c("CMD", "INSTALL", "--no-multiarch", "--no-test-load", paste0("--library=", shQuote(lib)), shQuote(root)),
    stdout=TRUE, stderr=TRUE))
if (!file.exists(file.path(lib, "Rez"))) {
    cat(log, sep="\n")
    stop("Rez does not install, see above")
}
if ("Rez" %in% loadedNamespaces()) stop("another Rez is loaded already, eg, by .Rprofile: run tools/rez.sh test local")
library(Rez, lib.loc=lib)
cat(R.version.string, R.version$platform, "Rez", as.character(packageVersion("Rez")), "\n")
tests = testthat::test_dir(file.path(root, "tests", "testthat"), package="Rez", load_package="installed",
    filter=if (length(commandArgs(TRUE))) commandArgs(TRUE)[1],
    reporter=testthat::CheckReporter, stop_on_failure=FALSE)
res = as.data.frame(tests)
bad = res$failed > 0 | res$error
warned = unlist(lapply(tests, function(t) lapply(t$results, function(r) if (inherits(r, "expectation_warning")) paste0(t$test, ": ", substr(conditionMessage(r), 1, 200)))))
if (length(warned)) cat("warnings:", unique(warned), sep="\n    ")
cat(sprintf("%d of %d cases passed\n", sum(!bad), nrow(res)))
if (any(bad)) cat("failed:", res$test[bad], "\n")
quit(status=as.integer(any(bad) || !nrow(res)))
