# Rez
R package: convenience functions to read, recode, test and plot data.

| You want to | Read |
|---|---|
| analyze data with Rez | `inst/guide.md`, or in R `ez.guide()`; `ez.guide("word")` searches all functions |
| change Rez | this file |
| install, upgrade R or packages, publish | `README.md` |

## Map
- `R/`: the first line of each file says what it is for (`head -qn1 R/*.R`). The name starts with its area: basic, frame, io, label, os, plot, stats. `helpers.R` has what all areas share, `imports.R` the imports.
- `tests/testthat/test-<area>.R`: cases of each area, accepted results in `golden/`. The other test files: see README.md.
- `inst/guide.md`: how to use Rez. Its code runs as a test. `ez.guide()` prints it and the vignette (`vignettes/Rez.Rmd`) shows it: change only the guide.
- `inst/install.sh`, `inst/install.ps1`: install or upgrade R and Rez with uvr in `~/uvr/rho`, also run from the web. They do the same: change both. What can be done in R is in `ez.setup()` (`R/os-setup.R`).
- `tools/cran.sh`: makes the version of Rez for CRAN, without `R/os.R` and `R/os-setup.R`, and without default file names (`tools/cran.R` takes them out: `path=NULL` if the function checks `is.null(path)`, else no default). The other files must not use what is in these two (`test-package.R`).
- `tools/site.R`: makes the website after every push. It groups the functions by their file, with the first line of the file as title: keep these lines readable.
- Generated, never edit: `man/`, `NAMESPACE`. `tools/results/` is the output of the last test (not in git).

## Work loop
1. Find the function: `grep -n "^ez.name = " R/*.R`. Its help is above it.
2. Change it, and add a case to `tests/testthat/test-<area>.R`.
3. `tools/rez.sh test -f <area>`: one area on one machine.
4. After changing `#'` comments or exports: `tools/rez.sh document`.
5. At the end `tools/rez.sh test`: everything on macOS, and `test-os.R` on Windows and Linux, about 3 minutes. Put tests that depend on the system into `test-os.R`. After a large change `tools/rez.sh test --all`: everything on all three, about 9 minutes (a reset machine first needs `tools/rez.sh setup`). The last lines list the failed cases, the details are in `tools/results/MACHINE.log`.
6. Add a line to `NEWS.md` for what a user will notice, under `# Rez (development version)`: add this title at the top if it is missing. `publish.sh` replaces it with the version, which is the date.
7. Review every difference before `tools/rez.sh baseline NAME...`; accept only what is intended.

`tools/rez.sh test local` runs all tests on this computer, in half a minute and without its `.Rprofile`. Do not run Rez here in another way: the installed one is loaded first and may be older.

## Rules
Style (enforced by `test-package.R`):
- `=` to assign, `TRUE`/`FALSE`, 4 spaces, `fun = function(...)`.
- Help: title in lower case without a period, `@description` only if it says more than the title, every argument with `@param`. Order: title, description, details, param, inheritParams, return, note, examples, seealso, family, rdname, export. Arguments with the same meaning as in another function: `@inheritParams`. Second names of a function: `@rdname`. Examples are R code, everything else in them is a comment.
- Argument names, the same everywhere: `df` data frame, `x` vector (or either), `col` columns of the data, `cols` number of plot columns, `ord` new order, `path` file or folder, `data` what a save function writes, `package`, `pattern`/`replacement`/`ignore.case`, `fun`, `code`, `cor.method`, `digits`, `xangle`, `text.size`, `line.width`, `print2scr`, `p.style`. An argument that chooses between ways takes words, not numbers, and is checked with `.choice`. On and off are `TRUE`/`FALSE`. New names: lower case with dots.
- Function names: `ez.` and one word without more dots, starting with what it is about, so that Tab lists them together: `ez.colrn`, `ez.factorname`, `ez.labelvar`. Exception: checks that return TRUE or FALSE are named as in base R: `is.empty`, `is.datelike`.

Packages:
- Call other packages as `pkg::fun()`. Names used without `pkg::` are imported in `R/imports.R` only.
- Never alias a function of another package (`f = pkg::g`), which freezes its code when Rez is installed. Write `f = function(...) pkg::g(...)`.
- Every package a function needs goes to Imports, so that all functions run after a plain install. Suggests is for the tests and documentation only.
- The versions are pinned in DESCRIPTION only. Do not add code for older versions.

Code:
- Shared helpers, use them instead of repeating code: `.cmd` (reads "y~x|z,a", "y~x+a+b||z", "y~x/g" etc: list the forms that the function accepts, never split the text yourself. The help of all forms is `?ez.cmd` in `R/guide.R`), `.run.tests` (what the functions for many y and x do around their test), `.each.col` (a function on a vector or on columns), `.args`/`.again` (call the function itself again with some arguments changed), `.fit.lm`, `.keep.seed` (never `set.seed` in the user's session), `.residual.p` (p values of residualized models).
- Plot functions are written as normal code in `.plot(name, df, {...})`, which runs it and returns it as text in `pp$gghistory`. `!!value` inserts a value, and what is NULL is left out. The recorded code sees only `df` and Rez: that is a feature, keep it runnable by the user. Add an example of a new plot to `R/plot-gallery.R`.
- Statistics: check a new or changed result in `tests/testthat/test-verify.R` against base R or a published formula, not against Rez's own earlier output.
- Labels (`R/label.R`) are plain attributes, without the class of haven, which ggplot2 cannot use for colors. Read value labels with `.value.labels` and match them by code (`.code2label`), never by position. SPSS files (`R/io.R`) use haven. Test with `is.null(dim(x))`, not `is.vector(x)`, which is FALSE with labels. A function that takes data goes into one of the lists of `test-label-all.R`.

Publishing:
- `publish.sh` and `Publish.app/Contents/Resources/script` are copies of each other. publish.sh tests here, commits and pushes, and with `--cran` submits to CRAN (`tools/cran.sh --submit`): do not run it unasked. `ez.updateself()` can run it too. GitHub then runs all tests on three systems (`.github/workflows/push.yml`).
- What updates an installed Rez, with uvr or in a normal library: README.md, Publish.
