# Using ezR for an analysis

For people and AI agents. ezR wraps common steps of an analysis: read, check, recode, test, plot, save. The R code below runs as a test of the package, so it works as written.

## Find a function

```r
library(ezR)
ez.guide("outlier")     # all functions about a topic (regular expression)
ez.guide("ez.lms")      # the full help of one function
```

From a shell: `Rscript -e 'ezR::ez.guide("outlier")'`

## A typical analysis

```r
d = MASS::survey                                          # or ez.readx("data.xlsx"), ez.reads("data.sav"), ez.readt("data.csv")
ez.vi(d)                                                  # overview: columns, types, missing values
ez.vi(d$Pulse, plot=FALSE)                                # one column: values, mean, SD, range
d = ez.recode(d, "Smoke", "NA=NA; 'Never'='no'; else='yes'")   # NA=NA keeps NA
d$Pulse = ez.outlier(d$Pulse, method="z", cutoff=3, fillout="na")

r = ez.anovas1b(d, "Pulse|Exer")                          # one-way anova with posthoc tests
r = ez.anovas1b(d, "Pulse|Exer+Age")                      # ancova
r = ez.lms(d, "Pulse~Height+Age", model="lm")             # regression, Age is a covariate
r = ez.lms(d, c("Pulse","Wr.Hnd"), c("Height","Age"), model="lm")   # each y with each x
r = ez.logistics(mtcars, "am", "wt", covar="hp")          # odds ratio
r = ez.fishers(d, "Smoke", "Sex")                         # two categorical variables

pp = ez.barplot(d, "Pulse|Exer Sex")                      # means with standard errors
pp = ez.scatterplot(d, "Wr.Hnd~Height|Sex")
```

Save the results and a plot:

```r
folder = tempdir()                                        # your output folder
ez.savex(r, file.path(folder, "result.xlsx"))
png(file.path(folder, "plot.png"), width=1600, height=1200, res=200); print(pp); dev.off()
```

## How the functions work

- **Results are printed and also returned.** The tests print APA text and return a data frame invisibly, one row per test (with several y and several x: a list of data frames). Assign it (`r = `) and take numbers from it, not from the printed text.
- **Data is never changed in place.** Assign the result: `d = ez.recode(d, ...)`.
- **Variables are named in one string**, y first:

  | string | meaning |
  |---|---|
  | `"y\|x"`, `"y\|x z"`, `"y\|x z a"` | groups: `ez.barplot`, `ez.lineplot`, `ez.mvi` |
  | `"y\|x+a+b"` | with covariates a and b: `ez.anovas1b`, `ez.barplot` |
  | `"y~x+a+b"` | `ez.lms`, `ez.scatterplot`; add `\|z` for groups |
  | `"x"`, `"x\|z"`, `"x\|z a"` | counts and distributions: `ez.countplot`, `ez.hist` |

- **Columns** (`col`, `cols`, `y`, `x`, `covar`) can be names, numbers, or text for `dplyr::select`, such as `"a:c"` or `"starts_with('q')"`. `ez.selcol(d, ...)` shows which columns that gives.
- **Missing values** are left out for each test separately, so n differs between tests. It is in the result.
- **Several tests**: the columns `bonferroni` and `fdr` are corrected for the tests of one call only.
- **Plots**: `pp$gghistory` is the ggplot2 or lattice code of the plot, to copy and adapt. `ez.gallery()` draws one of every kind.
- **Labels of SPSS files** are kept in the attributes `label` and `labels`. `ez.2label` turns codes into labels, `ez.2value` turns factors into numbers.

## Know the limits

- `ez.recode`: `else` includes missing values. Without `NA=NA` before it, they get the value of `else`.
- `ez.lms` standardizes, so the slope is a beta. A predictor x with 3 or more levels is used as a number, and a message says so: use `ez.anovas1b` for groups. As a covariate it is dummy coded.
- `ez.lms` without `model` runs four models: the usual one and three robust ones. Decide before looking at p. Use `model="lm"` for the usual one.
- `ez.logistics` reports only the second against the first level of an x with 3 or more levels.
- `ez.anovas1b` is for one between-subject factor. There is no function for repeated measures, mixed models or interactions: use `stats::aov`, `nlme` or `lme4`.
- `ez.outlier` removes values from a vector by default, so it gets shorter. Use `fillout="na"` for a column.
- `ez.citen` counts citations in PubMed only, and `TitleMatch` 0 means that the article was not found.

## Files

`ez.cp ez.mv ez.rn ez.rm ez.mkdir ez.lns ez.ls ez.lsd ez.fls` follow the same rules as the Python package ez.

- `ez.ls("*.csv", "folder")`: the pattern comes first and uses wildcards. For a regular expression write `regex=`.
- `ez.cp("a.txt", "new")` makes `new/a.txt`. A new name with an extension is a file. End a new folder's name with `/` if it has a dot.
- `ez.cp("a", "b")` for a folder makes `b` a copy of `a`, and `ez.mv("a", "b")` renames it. If `b` exists, or with `"b/"`, it becomes `b/a`.
- A missing source is an error, and folders are never merged. Such an error changes nothing.
- `ez.cp` and `ez.mv` replace an existing file. Only `ez.mv` into a folder that has a file with this name is an error.
- `ez.rm` deletes for good, without asking, and ignores what does not exist.
- `ez.cd()` goes to the folder of the script, `ez.cf()` to the one in Finder, or in xplorer2 on Windows.

## In scripts and for agents

- `Rscript` has no screen: open a file with `png()` or `pdf()` before a plot, otherwise it goes to `Rplots.pdf`.
- `ez.vx(d)` and `ez.xl(d)` open Excel, only in an interactive session. `ez.vx(d, file="overview.xlsx")` writes the file everywhere.
- These act outside the analysis, so ask the user first: `ez.notify` (sends a message to the user's phone), `ez.setup` (settings of RStudio), `ez.rm`, `ez.mv`, `ez.rn` (files), `ez.install`, `ez.uninstall`, `ez.updateself` (packages), `ez.clear` (deletes all variables), `ez.citen` (sends the titles to PubMed).
- Report the versions with the results: `ez.whos()`.
