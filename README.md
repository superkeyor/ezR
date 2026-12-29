# ezR
ez Zhu's miscellaneous R functions

## Install
ezR is developed and tested with one R version and one dated CRAN snapshot, both named in [DESCRIPTION](DESCRIPTION) (`Config/ezR/r-version`, `Config/ezR/cran-snapshot`). Use the same ones to get the tested behaviour. There are two ways, which can be used side by side.

**With its own R.** This installs [uvr](https://github.com/nbafrank/uvr), the R version, ezR and all packages for you alone, without admin rights, in `~/uvr/rho`. An R you already have is not touched.

```bash
# macOS, Linux
curl -fsSL https://raw.githubusercontent.com/superkeyor/ezR/master/inst/install.sh | bash
```
```powershell
# Windows
irm https://raw.githubusercontent.com/superkeyor/ezR/master/inst/install.ps1 | iex
```

RStudio then uses this R. To use it in the terminal as well, and for the other options, see the help of [install.sh](inst/install.sh) (`-h`) or [install.ps1](inst/install.ps1) (`-Help`). To move to a newer ezR with its R and packages, run the script with `--upgrade` (`-Upgrade`).

**Into the R you have.** This installs every package that any ezR function needs:

```r
options(repos = c(CRAN = "https://packagemanager.posit.co/cran/YYYY-MM-DD"))   # the date in DESCRIPTION
install.packages("remotes")
remotes::install_github("superkeyor/ezR")
ezR::ez.setup()                                                                # once: fonts for plots
```

In R, `ez.repo("pinned")` sets the same snapshot. On Windows on ARM, set the environment variable `CLI_NO_THREAD=true` first. Without it, cli 3.6.6 crashes R at exit, and packages fail to install with "lazy loading failed".

### Add packages
With uvr, use `ez.install("x")`, `ez.github("user/repo")` and `ez.remove("x")` in R, or `uvr add x` in the folder of the project: uvr then records them. `install.packages("x")` also works, but uvr does not know the package, so it is missing when the library is made again, and another version of a package that uvr manages is put back by the next `uvr sync` or `uvr add`.

## Use
The [guide](inst/guide.md) shows a typical analysis, how to work with labels of SPSS data, how the functions work and their limits. In R:

```r
ez.guide()              # the guide
ez.guide('outlier')     # all functions about a topic
ez.guide('ez.lms')      # the full help of a function
```

To change the package, by hand or with an AI agent, see [AGENTS.md](AGENTS.md).

## See all plots
```r
ez.gallery()                              # every kind of plot in one image, each with its code
ez.gallery('scatter.png', 'scatter')      # only some of them
```

## Try a change
```r
pkgload::load_all("path/to/ezR")          # the functions of this folder instead of the installed ones, until R restarts
```

## Test
`tools/ezr.sh` does everything below; `tools/ezr.sh -h` lists its commands. It runs on the macOS, Windows and Linux test machines of `testkit`, or on this computer with `test local`, in a temporary folder and library (about half a minute).

```bash
tools/ezr.sh setup                # a new or reset machine: install the pinned R where it is missing
tools/ezr.sh test                 # after a change: all tests on macOS, and on Windows and Linux those that depend on the system
tools/ezr.sh test --all           # all tests on all three
tools/ezr.sh test -f stats        # only the test files with this in their name, on one machine
tools/ezr.sh baseline scatter     # accept the new result of the case "scatter"
```

There are four kinds of tests in `tests/testthat`:
- **Behaviour**: `test-<area>.R` has cases for the functions in `R/<area>*.R`. Their accepted results are in `golden/`. `test-calls.R` does the same for many ordinary calls, one line each.
- **Analyses** (`test-analysis.R`): the statistics must equal those of direct calls to R's own functions.
- **Verification** (`test-verify.R`): the statistics on random data with missing values and unequal groups must equal independent calculations (base R or the published formula). There is also a test for each bug that was found.
- **Code** (`test-package.R`): every call into another package must exist there and accept the arguments given, every function and argument must have help, and all files must have the same style. `test-guide.R` runs the code of the guide.

## Upgrade the packages
```bash
tools/ezr.sh upgrade              # pin yesterday's snapshot (or give a date) and test with it
```

1. The output lists the packages that changed (`old -> new`), then the failing tests. A deprecated function counts as a failure, so it shows up before it is removed.
2. Fix the code and run `tools/ezr.sh test --all` until only intended differences are left, then accept those with `baseline`. Compare `tools/results/MACHINE/gallery.png`, an image of all plots, by eye with that of the last version. `git diff tests` shows what was accepted.
3. To give up, go back with `tools/ezr.sh upgrade OLD_DATE`.

4. Publish, see below.

A package that left CRAN stops the upgrade with `NOT IN SNAPSHOT`: replace it in the code, or stay on the old date.

## Upgrade R
1. Change `Config/ezR/r-version` in DESCRIPTION. Take a version that uvr has for macOS, Windows and Linux (`uvr r install X.Y.Z`), or `inst/install.*` fails.
2. Run `tools/ezr.sh setup`, which installs it on the test machines. If the macOS installer is not found, look up its folder on <https://cran.r-project.org/bin/macosx/> and change it in `setup_on`.
3. Run `tools/ezr.sh upgrade`. A new R minor version (4.6 to 4.7) starts with an empty library, so all packages are installed. Continue as in "Upgrade the packages".

## Tests on GitHub
[![Test](https://github.com/superkeyor/ezR/actions/workflows/push.yml/badge.svg)](https://github.com/superkeyor/ezR/actions/workflows/push.yml)
[![Monthly test](https://github.com/superkeyor/ezR/actions/workflows/monthly.yml/badge.svg)](https://github.com/superkeyor/ezR/actions/workflows/monthly.yml)

GitHub mails you when a run fails, never when it passes. To run a test at any time: Actions, the name of the test, Run workflow.

### After every push
"Test" runs all tests on macOS, Windows and Linux with the pinned versions, so it also covers what `publish.sh` does not test here. ezR is already published then: if it fails, fix the code and publish again. A summary of what failed is on the page of the run and in its log. A new push stops the test of the one before.

### Monthly
On the 1st of each month, "Monthly test" runs all tests on macOS, Windows and Linux with the pinned versions, with the pinned R and the newest packages, and with every newer R and the newest packages.

- **Skipped:** no mail, only a warning on the page of the run. uvr does not have a newer R for this system yet.
- **Passed:** no mail. ezR can move to the newest versions, see "Upgrade R" and "Upgrade the packages".
- **Failed:** one mail from GitHub, with a link to the run. Its page has a summary of what failed, also in the log of the job `report`.

| Failed | Reason |
|---|---|
| pinned versions | the test computers of GitHub changed, or the pinned versions can no longer be installed |
| only with the newest packages | a package changed: fix the code, as in "Upgrade the packages" |
| only with a newer R | R changed |
| `NOT IN SNAPSHOT` | a package is missing for this R: wait, or replace the package |

The test changes nothing in `master`, so there is nothing to pull. It keeps a list of its results in the branch `monthly-log`. `tools/monthly.sh test R DATE` runs the same test on this computer, without R and DATE the one after a push.

GitHub sends the mail to the account that created the schedule, last changed its `cron` line, or [turned the workflow on again](https://docs.github.com/en/actions/concepts/workflows-and-actions/notifications-for-workflow-runs) after it was off. If you ever turn it off, turn it on again from your own account, not with a bot.

## Publish
Run `bash publish.sh` (or `Publish.app`, or `ez.updateself()` in RStudio). It
1. regenerates the documentation,
2. runs all tests on this computer. If one fails, it stops: nothing is committed, pushed or installed,
3. commits everything in this folder as "update" and pushes, which starts the test on GitHub,
4. updates the ezR installed on this computer.

For an urgent fix, `bash publish.sh --no-test` skips step 2. After a large change, or one that depends on the system, run `tools/ezr.sh test --all` first: Windows and Linux are otherwise tested only after the push.

It needs the pinned R and packages on this computer: `~/uvr/rho` with `roxygen2` and `testthat` added, or `Rscript tools/deps.R`.

If nothing is uncommitted, `publish.sh` stops without doing anything. After a commit by hand: `git push`, then update as below.

### Update an installed ezR
The version number does not have to change: the newest commit counts.

| Command | Installed with uvr (`~/uvr/rho`) | In a normal R library |
|---|---|---|
| `publish.sh`, after the push | ezR, and R and the packages if their pins changed | ezR only |
| `ez.updateself()` where the source is in `~/Dropbox/Apps/RStudio/ezR` (macOS) | runs `publish.sh`, then restarts R in RStudio (variables stay) | the same |
| `ez.updateself()` elsewhere, or with `force=TRUE` | as `publish.sh`, without publishing; on Windows it prints the command to run | ezR only |
| `inst/install.sh --upgrade`, `inst/install.ps1 -Upgrade` | as `publish.sh`, without publishing | - |

Restart R afterwards. A uvr project with its own ezR is not updated by these: run `uvr update ezR` in its folder. Packages that ezR no longer needs are removed. After a change of the pins, GitHub can deliver the old ones for some minutes; an upgrade on another computer then says to run it again. `publish.sh` takes them from the DESCRIPTION here.
