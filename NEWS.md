# Rez (development version)

- The package ezR is now called Rez: `library(Rez)`, `Rez::ez.barplot`. The functions keep their names. The version on GitHub has everything, the one for CRAN (`tools/cran.sh`) leaves out the tools that change the computer, eg, `ez.setup` and `ez.install`.
- `ez.gallery(NULL)` makes a temporary image. In the version for CRAN, nothing is saved in the current folder unless you name the file: `ez.savet`, `ez.savex`, `ez.savexlist`, `ez.export` and `ez.logon` need `path`, `ez.corrmatrix(df)` only returns the table, and `ez.gallery()` makes a temporary image.
- All functions with their help and plots are at <https://superkeyor.github.io/Rez/reference/>.
- The guide is also a vignette in the version for CRAN: `vignette("Rez")`.
- The authors of code that Rez has adapted are named in `DESCRIPTION`.
- Every cmd has one form, `y ~ x + covariates | groups, groups / person`, eg, `"mpg~cyl|am,gear"` or `"extra~group/ID"`. Spaces are ignored. `?ez.cmd` explains it. The old forms `y|x`, `y|x z`, `y|x,g` and `x1/x2` stop with an error.
- `ez.r` prints the table of missing correlations in the console, and no longer writes `CorrNACounts` into the workspace.
- The default palette is now called `Default`: `ez.palette("Default")`. The colors are the same.
- Arguments that choose between ways take words, not numbers.
- Plots find Times New Roman on Windows and in pdf files. `ez.setup` offers to install it on Debian and Ubuntu.
- Fewer packages to install: `colorRamps`, `data.table`, `DescTools`, `latticeExtra`, `psych`, `sfsmisc` and `tibble` are no longer needed. The results are the same. `ez.transpose` takes only `keep.names` and `make.names`.
- `publish.sh` tests before it publishes, and GitHub tests after every push.

# Rez 2026.12.26

- File functions follow the same rules as in the Python package ez, and check what is saved. New: `ez.cf`.
- `ez.recode` is rewritten.
- Installers with uvr, `ez.setup` and `ez.notify`. `ez.gmail` is removed.
- R 4.6 with pinned packages, the same argument names everywhere, and tests on macOS, Windows and Linux.
