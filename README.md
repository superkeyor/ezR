# Rez
R made easy: convenience functions to read, recode, test and plot data. All functions with their help and plots: <https://superkeyor.github.io/Rez/reference/>

```r
library(Rez)
ez.vi(iris)                                      # overview: columns, types, missing values
r = ez.anovas1b(iris, "Sepal.Length~Species")    # anova with posthoc tests, printed in APA style
ez.barplot(iris, "Sepal.Length~Species")         # means with standard errors
```

There are two versions with the same name and the same functions for data:

| | CRAN | GitHub (full) |
|---|---|---|
| For | most users | several computers with the same R and packages, development |
| Install | `install.packages("Rez")`, once it is there | see [Install](#install) |
| Read, recode, test, plot, save | yes | yes |
| Tools that change the computer, eg, `ez.setup`, `ez.install`, `ez.updateself` | no | yes |
| Default names of files | no, eg, `ez.savex(df)` needs a path | yes |
| Update | `update.packages()` | `ez.updateself()` |

## Install
This is about the full Rez.

Rez is developed and tested with one R version and one dated CRAN snapshot, both named in [DESCRIPTION](DESCRIPTION) (`Config/Rez/r-version`, `Config/Rez/cran-snapshot`). Use the same ones to get the tested behaviour. There are two ways, which can be used side by side.

**With its own R.** This installs [uvr](https://github.com/nbafrank/uvr), the R version, Rez and all packages for you alone, without admin rights, in `~/uvr/rho`. An R you already have is not touched.

```bash
# macOS, Linux
curl -fsSL https://raw.githubusercontent.com/superkeyor/Rez/master/inst/install.sh | bash
```
```powershell
# Windows
irm https://raw.githubusercontent.com/superkeyor/Rez/master/inst/install.ps1 | iex
```

RStudio then uses this R. To use it in the terminal as well, and for the other options, see the help of [install.sh](inst/install.sh) (`-h`) or [install.ps1](inst/install.ps1) (`-Help`). To move to a newer Rez with its R and packages, run the script with `--upgrade` (`-Upgrade`).

**Into the R you have.** This installs every package that any Rez function needs:

```r
options(repos = c(CRAN = "https://packagemanager.posit.co/cran/YYYY-MM-DD"))   # the date in DESCRIPTION
install.packages("remotes")
remotes::install_github("superkeyor/Rez")
Rez::ez.setup()                                                                # once: fonts for plots
```

In R, `ez.repo("pinned")` sets the same snapshot. On Windows on ARM, set the environment variable `CLI_NO_THREAD=true` first. Without it, cli 3.6.6 crashes R at exit, and packages fail to install with "lazy loading failed".

### Add packages
With uvr, use `ez.install("x")`, `ez.github("user/repo")` and `ez.remove("x")` in R, or `uvr add x` in the folder of the project: uvr then records them. `install.packages("x")` also works, but uvr does not know the package, so it is missing when the library is made again, and another version of a package that uvr manages is put back by the next `uvr sync` or `uvr add`.

## Use
The [guide](inst/guide.md) shows a typical analysis, how to work with labels of SPSS data, how the functions work and their limits.

| You want | In R |
|---|---|
| the guide | `ez.guide()`, or `vignette("Rez")` with the version of CRAN |
| the functions about a topic | `ez.guide("outlier")` |
| the help of a function | `?ez.lms`, or `ez.guide("ez.lms")` as plain text |
| a list of all functions | `help(package = "Rez")`, or the [website](https://superkeyor.github.io/Rez/reference/) |
| every kind of plot, with its code | `ez.gallery()` |

To change the package, by hand or with an AI agent, see [AGENTS.md](AGENTS.md).

## See all plots
```r
ez.gallery()                              # every kind of plot in one image, each with its code
ez.gallery('scatter.png', 'scatter')      # only some of them
```

## Try a change
```r
pkgload::load_all("path/to/Rez")          # the functions of this folder instead of the installed ones, until R restarts
```

## Test
`tools/rez.sh` does everything below; `tools/rez.sh -h` lists its commands. It runs on the macOS, Windows and Linux test machines of `testkit`, or on this computer with `test local`, in a temporary folder and library (about half a minute).

```bash
tools/rez.sh setup                # a new or reset machine: install the pinned R where it is missing
tools/rez.sh test                 # after a change: all tests on macOS, and on Windows and Linux those that depend on the system
tools/rez.sh test --all           # all tests on all three
tools/rez.sh test -f stats        # only the test files with this in their name, on one machine
tools/rez.sh baseline scatter     # accept the new result of the case "scatter"
```

There are four kinds of tests in `tests/testthat`:
- **Behaviour**: `test-<area>.R` has cases for the functions in `R/<area>*.R`. Their accepted results are in `golden/`. `test-calls.R` does the same for many ordinary calls, one line each.
- **Analyses** (`test-analysis.R`): the statistics must equal those of direct calls to R's own functions.
- **Verification** (`test-verify.R`): the statistics on random data with missing values and unequal groups must equal independent calculations (base R or the published formula). There is also a test for each bug that was found.
- **Code** (`test-package.R`): every call into another package must exist there and accept the arguments given, every function and argument must have help, and all files must have the same style. `test-guide.R` runs the code of the guide.

## Upgrade the packages
```bash
tools/rez.sh upgrade              # pin yesterday's snapshot (or give a date) and test with it
```

1. The output lists the packages that changed (`old -> new`), then the failing tests. A deprecated function counts as a failure, so it shows up before it is removed.
2. Fix the code and run `tools/rez.sh test --all` until only intended differences are left, then accept those with `baseline`. Compare `tools/results/MACHINE/gallery.png`, an image of all plots, by eye with that of the last version. `git diff tests` shows what was accepted.
3. To give up, go back with `tools/rez.sh upgrade OLD_DATE`.

4. Publish, see below.

A package that left CRAN stops the upgrade with `NOT IN SNAPSHOT`: replace it in the code, or stay on the old date.

## Upgrade R
1. Change `Config/Rez/r-version` in DESCRIPTION. Take a version that uvr has for macOS, Windows and Linux (`uvr r install X.Y.Z`), or `inst/install.*` fails.
2. Run `tools/rez.sh setup`, which installs it on the test machines. If the macOS installer is not found, look up its folder on <https://cran.r-project.org/bin/macosx/> and change it in `setup_on`.
3. Run `tools/rez.sh upgrade`. A new R minor version (4.6 to 4.7) starts with an empty library, so all packages are installed. Continue as in "Upgrade the packages".

## Tests on GitHub
[![Test](https://github.com/superkeyor/Rez/actions/workflows/push.yml/badge.svg)](https://github.com/superkeyor/Rez/actions/workflows/push.yml)
[![Monthly test](https://github.com/superkeyor/Rez/actions/workflows/monthly.yml/badge.svg)](https://github.com/superkeyor/Rez/actions/workflows/monthly.yml)

GitHub mails you when a run fails, never when it passes. To run a test at any time: Actions, the name of the test, Run workflow.

### After every push
"Test" runs all tests on macOS, Windows and Linux with the pinned versions, so it also covers what `publish.sh` does not test here. Rez is already published then: if it fails, fix the code and publish again. A summary of what failed is on the page of the run and in its log. A new push stops the test of the one before.

"Website" makes <https://superkeyor.github.io/Rez> from the README, the guide, `NEWS.md` and the help (`tools/site.R`).

### Monthly
On the 1st of each month, "Monthly test" runs all tests on macOS, Windows and Linux with the pinned versions, with the pinned R and the newest packages, and with every newer R and the newest packages. It also makes the version for CRAN, and runs CRAN's own check on it on Linux (`tools/monthly.sh check`).

- **Skipped:** no mail, only a warning on the page of the run. uvr does not have a newer R for this system yet.
- **Passed:** no mail. Rez can move to the newest versions, see "Upgrade R" and "Upgrade the packages".
- **Failed:** one mail from GitHub, with a link to the run. Its page has a summary of what failed, also in the log of the job `report`.

| Failed | Reason |
|---|---|
| pinned versions | the test computers of GitHub changed, or the pinned versions can no longer be installed |
| only with the newest packages | a package changed: fix the code, as in "Upgrade the packages" |
| only with a newer R | R changed |
| CRAN check | an ERROR or WARNING of the check. A NOTE does not fail, it is only in the log |
| `NOT IN SNAPSHOT` | a package is missing for this R: wait, or replace the package |

The test changes nothing in `master`, so there is nothing to pull. It keeps a list of its results in the branch `monthly-log`. `tools/monthly.sh test R DATE` runs the same test on this computer, without R and DATE the one after a push.

GitHub sends the mail to the account that created the schedule, last changed its `cron` line, or [turned the workflow on again](https://docs.github.com/en/actions/concepts/workflows-and-actions/notifications-for-workflow-runs) after it was off. If you ever turn it off, turn it on again from your own account, not with a bot.

## The version for CRAN
CRAN does not allow what some functions do, eg, changing the settings of the computer. So `tools/cran.sh` makes a second Rez without `R/os.R` and `R/os-setup.R`, and without the default names of files (`path="RData.xlsx"` becomes `path`), new each time in `tools/results/cran`, and runs CRAN's check on it. Never edit it there.

Both have the same name, so one replaces the other in a library: `install.packages("Rez")` or `update.packages()` can replace the full Rez with the one of CRAN. An install from GitHub, as above, brings the full one back.

To submit: `bash publish.sh --cran` in a terminal. It publishes to GitHub as below, runs all tests on the test machines and CRAN's check, shows what CRAN has now, asks, and uploads. Then click the link that CRAN sends by email. An update needs a higher `Version` in DESCRIPTION than CRAN has: publishing sets it to the date. If there is nothing left to publish, raise it yourself. An archived package goes the same way, with a message that says what was fixed.

Submit when CRAN asks for a fix or there is something new, at most every 1-2 months. CRAN always installs the newest packages, so the monthly test shows early what will break. CRAN archives a package when its check fails and nobody fixes it in time.

## Publish
Run `bash publish.sh` (or `Publish.app`, or `ez.updateself()` in RStudio). It
1. sets `Version` in DESCRIPTION to the date, and puts it in NEWS.md in place of "development version",
2. regenerates the documentation,
3. runs all tests on this computer. If one fails, it stops: nothing is committed, pushed or installed,
4. commits everything in this folder as "update" and pushes, which starts the test on GitHub,
5. updates the Rez installed on this computer.

It never submits to CRAN without `--cran`. For an urgent fix, `bash publish.sh --no-test` skips step 3. After a large change, or one that depends on the system, run `tools/rez.sh test --all` first: Windows and Linux are otherwise tested only after the push.

It needs the pinned R and packages on this computer: `~/uvr/rho` with `roxygen2` and `testthat` added, or `Rscript tools/deps.R`.

If nothing is uncommitted, `publish.sh` stops without doing anything. After a commit by hand, which does not change the version: `git push`, then update as below.

### Update an installed Rez
The version number does not have to change: the newest commit counts.

| Command | Installed with uvr (`~/uvr/rho`) | In a normal R library |
|---|---|---|
| `publish.sh`, after the push | Rez, and R and the packages if their pins changed | Rez only |
| `ez.updateself()` where the source is in `~/Dropbox/Apps/RStudio/Rez` (macOS) | runs `publish.sh`, then restarts R in RStudio (variables stay) | the same |
| `ez.updateself()` elsewhere, or with `force=TRUE` | as `publish.sh`, without publishing; on Windows it prints the command to run | Rez only |
| `inst/install.sh --upgrade`, `inst/install.ps1 -Upgrade` | as `publish.sh`, without publishing | - |

Restart R afterwards. A uvr project with its own Rez is not updated by these: run `uvr update Rez` in its folder. Packages that Rez no longer needs are removed. After a change of the pins, GitHub can deliver the old ones for some minutes; an upgrade on another computer then says to run it again. `publish.sh` takes them from the DESCRIPTION here.
