# Everything the package calls without pkg:: is imported here, so nothing has to be attached by the user.
# The code that the plot functions record (pp$gghistory) should look like what a user writes, that is why ggplot2 is visible by name.
#' @import ggplot2
#' @import graphics
#' @import grDevices
#' @import stats
#' @import utils
#' @importFrom magrittr %>% %<>%
#' @importFrom lattice trellis.par.get
#' @importFrom rlang expr sym syms
NULL

# column names used in dplyr/ggplot2 calls, and variables set by evaluated code or with(). shell.exec and windowsFont(s) are only on Windows
utils::globalVariables(c(".", "avgAverage", "id...", "id....", "count", "gradient", "Hessian", "key", "missing_rate", "n", "n.pos", "nonmissing", "orindex", "p", "PC1", "pct", "pct.pos", "pmcrefcount", "se", "shell.exec", "theKey", "theValue", "value", "variable", "windowsFont", "windowsFonts", "zzaa"))
