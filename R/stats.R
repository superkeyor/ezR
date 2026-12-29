# p values, correlation, tables, effect sizes, d prime, citations, sample size

#' round half up, as taught in school: 0.055 to 0.06, 2.5 to 3
#' @details R's own \code{\link{round}} gives 2 for 2.5, and round and sprintf may give .05 for .055.
#' @param x a number or a vector of numbers
#' @param digits number of digits
#' @examples
#' round2(2.5, 0)    # 3
#' round(2.5, 0)     # 2
#' @export
round2 = function(x,digits) {
    # https://stackoverflow.com/a/62546554/2292993
    # R's native round/sprintf may round .055 -> .05
  posneg = sign(x)
  z = abs(x)*10^digits
  z = z + 0.5 + + sqrt(.Machine$double.eps)
  z = trunc(as.numeric(as.character(z)))
  z = z/10^digits
  (z)*posneg
}

.p = function(p,p.style='value',pe=FALSE,digits=3){
    .choice(p.style, c('value','sign','p','star','raw'))
    if (is.na(p)) {return(NA_character_)}
    # drop the leading 0: 0.05 -> .05
    no0 = function(x) gsub("^(\\s*[+|-]?)0\\.", "\\1.", x)
    fixed = function(d) no0(sprintf('%.*f',d,round2(p,d)))
    exponential = sprintf('%.*e',digits,p)

    if (p.style=='star') {
        return(as.character(cut(p, c(-Inf,.0001,.001,.01,.05,Inf), c('****','***','**','*','ns'), right=FALSE)))
    }
    if (p.style=='raw') {
        return(if (p<.001) exponential else no0(as.character(p)))
    }

    sign = '='
    if (p<.001 & pe) {
        value = exponential
    } else if (p<.001) {
        sign = '<'
        value = if (p<.0001) '.0001' else '.001'
    } else if (p<.005 | (p>=.045 & p<.055)) {
        # always 3 decimals where 2 would hide which side of .05 (or .001) it is
        value = fixed(3)
    } else {
        value = fixed(digits)
    }

    if (p.style=='p') return(paste('p',sign,value))
    if (p.style=='sign' | sign=='<') return(paste(sign,value))
    return(value)
}

#' format p values for a report in APA style
#' @param p a vector of p values
#' @param p.style how to write them, eg, for .00001, .0005, .003, .2:
#' \cr "value": < .0001, < .001, .003, .200
#' \cr "sign": < .0001, < .001, = .003, = .200
#' \cr "p": p < .0001, p < .001, p = .003, p = .200
#' \cr "star": ****, ***, **, ns (and * for p < .05)
#' \cr "raw": 1.000e-05, 5.000e-04, .003, .2, not rounded. pe is ignored
#' @param pe how to write p < .001: FALSE as < .001 or < .0001, TRUE as a number like 5.00e-04
#' @param digits 3 or 2 decimal places. p < .005 and p close to .05 always get 3
#' @return a vector of text
#' @examples
#' ez.p(c(.00001,.003,.2))                   # "< .0001" ".003" ".200"
#' ez.p(c(.00001,.003,.2), "p")              # "p < .0001" "p = .003" "p = .200"
#' ez.p(c(.00001,.003,.2), "p", digits=2)    # "p < .0001" "p = .003" "p = .20"
#' @export
ez.p = Vectorize(.p)

#' compare two vectors or data frames: how many values or rows are in both, or only in one
#' @details Prints the size of the union (Union) and the intersection (Inter), the number of all and of different values in x (LH) and y (RH),
#' how many are only in x (LH>) or only in y (<RH), and whether both have the same values. Duplicates count once in union and intersection.
#' @param x a vector or a data frame
#' @param y the vector or data frame to compare it with
#' @param value TRUE also prints the values that are only in x or only in y
#' @param ... passed to \code{\link[dplyr]{union}}, \code{\link[dplyr]{intersect}}, \code{\link[dplyr]{setdiff}}
#' @return nothing
#' @examples
#' ez.compare(1:3, 2:5, value=TRUE)
#' @export
ez.compare = function(x,y,value=FALSE,...) {
    if (is.data.frame(x)) {
            len=nrow
            cat(sprintf('comparing nrow for two data frame uniques: %s\t%s\n\n',deparse(substitute(x)),deparse(substitute(y)) ))
        } else {
            len=length
            cat(sprintf('comparing length for two vector uniques: %s\t%s\n\n',deparse(substitute(x)),deparse(substitute(y)) ))
        }

    # https://github.com/tidyverse/dplyr/issues/3238
    # union/intersect remove duplication
    cat( sprintf('\t\t\t\tUnion: %4.0f\n',len(dplyr::union(x,y,...))) )
    cat( sprintf('\t\tLH: %4.0f /%4.0f\t\t\t\tRH: %4.0f /%4.0f\n',len(x),len(unique(x)),len(y),len(unique(y))) )
    cat( sprintf('\t\t\t\tInter: %4.0f\n',len(dplyr::intersect(x,y,...))) )
    cat('\n')
    cat( sprintf('\t\tLH>: %4.0f\t\t\t\t<RH: %4.0f\n',len(dplyr::setdiff(x,y,...)),len(dplyr::setdiff(y,x,...))) )
    cat('set equal?\n')
    cat(dplyr::setequal(x,y,...))
    cat('\n\n')

    if (value) {
        cat('LH>: \n')
        dplyr::setdiff(x,y,...) %>% ez.vv(print2scr=FALSE) %>% cat('\n')
        cat('RH>: \n')
        dplyr::setdiff(y,x,...) %>% ez.vv(print2scr=FALSE) %>% cat('\n')
    }
    return(invisible(NULL))
}

#' values that are in y but not in x, the reverse of setdiff(x,y)
#' @param x a vector or a data frame
#' @param y a vector or a data frame
#' @param ... passed to \code{\link[dplyr]{setdiff}}
#' @examples
#' setdiff2(1:3, 2:5)    # 4 5
#' @export
setdiff2 = function(x, y, ...) {
    return(dplyr::setdiff(y,x,...))
}

#' standard error of the mean, without missing values
#' @details sd/sqrt(n), where n is the number of values that are not missing.
#' \cr See https://www.statsdirect.com/help/basic_descriptive_statistics/standard_deviation.htm
#' @param x a vector of numbers
#' @return a number
#' @examples
#' ez.se(c(1,2,3,4,NA))    # 0.6454972
#' @seealso \code{\link{ez.sd}} for the standard deviation, \code{\link{ez.scale}} for z scores
#' @export
ez.se = function(x) {
    # http://stackoverflow.com/a/7220087/2292993
    sqrt(var(x,na.rm=TRUE)/length(na.omit(x)))
}

#' standard deviation, same as \code{\link[stats]{sd}}
#' @details The square root of the variance, with the denominator n - 1.
#' @param ... passed to \code{\link[stats]{sd}}: a vector of numbers, and na.rm=TRUE to leave out missing values. Otherwise the result is NA if there are any
#' @return a number
#' @examples
#' ez.sd(c(1,2,3,4,NA), na.rm=TRUE)    # 1.290994
#' @seealso \code{\link{ez.se}} for the standard error of the mean, which always leaves out missing values, \code{\link{ez.scale}} for z scores
#' @export
ez.sd = function(...) stats::sd(...)

#' correlation matrix (r values only)
#' @details Uses \code{\link[Hmisc]{rcorr}}, which leaves out missing values for each pair of columns (pairwise deletion).
#' \cr r is NA for a pair with fewer than 2 values, or if a column hardly varies. A message then tells how many,
#' and the variable CorrNACounts in the workspace has the number for each column.
#' \cr Factors and text are used by their values, or by the order of their levels.
#' @param x a data frame or matrix
#' @param col the columns if x is a data frame, evaluated by \code{\link{ez.colsel}}. NULL=all columns
#' @param cor.method "pearson" or "spearman"
#' @param print2scr print the message about NAs in the result
#' @return a matrix of r values
#' @examples
#' ez.r(mtcars, c("mpg","wt","hp"))
#' @seealso \code{\link{ez.corrmatrix}} for a table with stars, \code{\link{ez.corrmap}} for a plot and p values, \code{\link{ez.scatterplots}}
#' @export
ez.r = function(x,col=NULL,cor.method="pearson",print2scr=TRUE) {
    if (is.data.frame(x) & !is.null(col)) {
        col=(ez.colsel(x,col))
        x=x[col]
    }

    # https://www.statmethods.net/stats/correlations.html
    # stats::cor(x, use, method)
    # x: Matrix or data frame
    # use:
    #   all.obs (assumes no missing data - missing data will produce an error),
    #   complete.obs (listwise deletion), and
    #   pairwise.complete.obs (pairwise deletion)
    # method:
    #   Options are pearson, spearman or kendall.
    # cor() does not produce tests of significance, although you can use the cor.test( ) function to test a single correlation coefficient.

    # rcorr uses pairwise deletion; however, you may still get warnings/errors/NAs for calcuating r, p
    # because too few samples, or too small variance (close to 0) after deletion
    result = Hmisc::rcorr(.cor.matrix(x),type=cor.method)$r
    CorrNACounts = data.frame(result) %>% ez.count(value=NA,dim=1) %>% tibble::rownames_to_column(var='variable') %>% dplyr::arrange(dplyr::desc(count))
    NAs = sum(CorrNACounts$count)

    if (NAs > 0) {
        if (print2scr) {ez.pprint(sprintf('Attention: %s NAs contained in the correlation matrix (see CorrNACounts in workspace).', NAs), color='red')}
        assign("CorrNACounts", CorrNACounts, envir = .GlobalEnv)
    }
    return(result)
}

#' cross table of two variables with percentages, optionally with tests, wrapper of \code{\link[gmodels]{CrossTable}}
#' @param df a data frame, or a vector (then x is the second vector)
#' @param x name of the column for the rows of the table
#' @param y name of the column for the columns of the table
#' @param prop.r show row percentages
#' @param prop.c show column percentages
#' @param prop.t show percentages of the total
#' @param digits number of digits
#' @param max.width columns printed side by side for a table with one variable
#' @param expected show expected counts
#' @param prop.chisq show the contribution of each cell to chi-square
#' @param chisq chi-square test
#' @param fisher Fisher's exact test
#' @param mcnemar McNemar test
#' @param resid show Pearson residuals
#' @param sresid show standardized residuals
#' @param asresid show adjusted standardized residuals
#' @param missing.include count NA as a level
#' @param format "SPSS" or "SAS"
#' @param dnn titles of the rows and columns, eg, c('Smoking','Sex'). NULL=the names of the variables
#' @param ... passed to \code{\link[gmodels]{CrossTable}}
#' @return the counts, percentages and tests as a list, invisibly
#' @examples
#' ez.table(mtcars, 'cyl', 'gear', fisher=TRUE)
#' ez.table(mtcars$cyl, mtcars$gear)
#' @seealso \code{\link{ez.table2}} for a simple table of one, two or more variables, \code{\link{ez.fishers}}
#' @export
ez.table = function(df, x, y=NULL, prop.r=TRUE, prop.c=TRUE, prop.t=TRUE, digits=1, max.width = 1,
                       expected=FALSE, prop.chisq=FALSE, chisq = FALSE, fisher=FALSE, mcnemar=FALSE,
                       resid=FALSE, sresid=FALSE, asresid=FALSE,
                       missing.include=FALSE,
                       format="SPSS", dnn = NULL, ...) {
    if (!is.null(y)) {
        # (df, x, y)
        if (is.null(dnn)) dnn=c(x,y)
        rows = df[[x]]; cols = df[[y]]
    } else {
        # (x, y)
        if (is.null(dnn)) dnn=gsub('^[\\w\\.]+\\$','',c(deparse1(substitute(df)),deparse1(substitute(x))),perl=TRUE)
        rows = df; cols = x
    }
    result = gmodels::CrossTable(ez.2factor(rows), ez.2factor(cols), digits=digits, max.width = max.width, expected=expected, prop.r=prop.r, prop.c=prop.c,
                       prop.t=prop.t, prop.chisq=prop.chisq, chisq=chisq, fisher=fisher, mcnemar=mcnemar,
                       resid=resid, sresid=sresid, asresid=asresid,
                       missing.include=missing.include,
                       format=format, dnn = dnn, ...)
    return(invisible(result))
}

#' table of counts for one, two or more variables, wrapper of \code{\link{ftable}}
#' @param x,... a data frame followed by names of columns without quotes (df, col1, col2, col3), or vectors (x, y, z)
#' @param dnn titles of the variables. NULL=their names
#' @param exclude values to leave out. NULL counts NA as well
#' @param row.vars numbers or names of the variables for the rows
#' @param col.vars numbers or names of the variables for the columns, by default the last one
#' @return the table, invisibly. It can be passed to prop.table() for proportions, or addmargins() for sums
#' @examples
#' ez.table2(mtcars, cyl)
#' result = ez.table2(mtcars, cyl, gear, am)
#' prop.table(result)
#' @seealso \code{\link{ez.table}}, with percentages and tests for two variables
#' @export
ez.table2 = function(x, ..., dnn=NULL, exclude = c(NA, NaN), row.vars = NULL,col.vars = NULL) {
    dots = as.list(substitute(list(...)))[-1L]
    if (is.data.frame(x)) {
        cols = vapply(dots, as.character, '')
        input = lapply(cols, function(col) x[[col]])
        if (is.null(dnn)) dnn = cols
    } else {
        input = list(x, ...)
        # named as the caller wrote them, get rid of df$
        if (is.null(dnn)) dnn = gsub('[\\w\\.]+\\$', '', vapply(c(list(substitute(x)),dots), deparse1, ''), perl=TRUE)
    }
    theTable = do.call(ftable, c(unname(lapply(input, ez.2factor)), list(exclude=exclude, row.vars=row.vars, col.vars=col.vars, dnn=unname(dnn))))

    print(theTable)

    return(invisible(theTable))
}

#' show how many complete cases are left with each number of variables, to choose which variables to keep
#' @details The variables are put in an order in which those with similar missing values are together (by the first principal component).
#' Then one variable after the other is left out from the end, and the cases without missing values are counted.
#' @param df a data frame
#' @param target one outcome variable that is always kept. Its mean in the complete cases is shown in a second plot, to notice when these differ
#' @param fixed variables that are always kept
#' @param point.size size of the points
#' @param point.shape shape of the points, see \code{\link[graphics]{pch}}
#' @param lab.size font size of the axis titles
#' @param text.size font size of the axis texts
#' @return a data frame, invisibly, with a row for each number of variables: sampleNum (complete cases), variableNum, targetMean,
#' and orderedVar, the variable that is added in this row
#' @examples
#' result = ez.maxnp(airquality, target="Temp")
#' result
#' @seealso \code{\link{ez.wherena}}
#' @export
ez.maxnp = function(df,target=NULL,fixed=NULL,point.size=10,point.shape=16,lab.size=18,text.size=16) {
    if (!is.null(target)) {target=ez.colsel(df,target); df %<>% ez.colorder(sprintf('%s first',target))}
    if (!is.null(fixed)) {fixed = ez.colsel(df,fixed); fixed = dplyr::setdiff(fixed,target)}

    # c() works even if target=NULL
    df01 = dplyr::select(df, -dplyr::any_of(c(target,fixed)))

    # df01: 0s and 1s without target, fix, completed vars, zeroVars for PCA
    df01[] = lapply(df01, function(v) as.numeric(!is.na(v)))

    # get rid of constant 1, for scale and proper pca solution
    # according to my test, if constant 1 into pca, you cannot scale and pca seems strange:
    # the constant var get loading of 0, in the middle of positive and negative laodings
    completedVars = ez.colsel(df01, which(colSums(df01) == nrow(df01)))
    zeroVars  = ez.colsel(df01, which(colSums(df01) == 0))
    if (!is.null(completedVars)) {df01 %<>% dplyr::select(-dplyr::all_of(completedVars))}
    if (!is.null(zeroVars)) {df01 %<>% dplyr::select(-dplyr::all_of(zeroVars))}

    ####************************************************************************************************
                                         ####*obsolete*####
    ####************************************************************************************************
    # no need to scale for pca, has the same scale 0/1 (well, still not same variance?)
    # in fact scale error if all 1 or 0, scale = TRUE cannot be used if there are zero or constant (for center = TRUE) variables

    # # https://stat.ethz.ch/pipermail/r-help/2006-April/104616.html
    # # duplicated to increse sample size if necessary
    # # because 'princomp' can only be used with more samples than variables
    # df01 = df01[rep(seq(nrow(df01)), each = ceiling(ncol(df01)/nrow(df01))),,drop=F]
    # pcaObj = stats::princomp(base::scale(df01))
    # pcaLoadings <- with(pcaObj, unclass(loadings)) %>% data.frame()
    # pcaLoadings %>% tibble::rownames_to_column() %>% arrange(Comp.1) %>% .$rowname %>% ez.vv()
    ####************************************************************************************************
                                         ####*obsolete*####
    ####************************************************************************************************

    ordered = NULL
    if (ncol(df01)>0) {
        PC1 = stats::prcomp(df01,scale=TRUE)$rotation[,1]
        # the sign of a component is arbitrary (depends on the computer)
        # here high loading=more 1s, which means fewer missing values
        if (sum((PC1-mean(PC1))*colMeans(df01))<0) PC1 = -PC1
        ordered = colnames(df01)[order(PC1,decreasing=TRUE)]
    }

    allvars = c(target,fixed,completedVars,ordered,zeroVars)
    # sample#, variable#, mean(target)
    counts = matrix(NA,nrow=length(allvars),ncol=3)
    # chop from the last var
    for (i in length(allvars):1) {
        vars = allvars[1:i]
        df[vars] %>% ez.dropna(print2scr = FALSE) -> df3
        counts[i,1] = nrow(df3)
        counts[i,2] = ncol(df3)

        # NA if df3 is empty
        if (!is.null(target) && nrow(df3)>0) counts[i,3] = mean(df3[[target]])
    }
    counts = data.frame(counts)
    colnames(counts) = c('sampleNum','variableNum','targetMean')
    counts$orderedVar = allvars

    # the plot() will not return an object. plot directly, hard to capture to an object
    # graphics::plot(x = variableNum, y = sampleNum)
    # lattice wants multiples of its own sizes
    bt = trellis.par.get("fontsize")$text ; bp = trellis.par.get("fontsize")$points
    text = function(label, size) list(label, cex=size/bt, fontfamily=RMN)
    scale = list(cex=text.size/bt, fontfamily=RMN)
    plotter = function(y, ylab, color) lattice::xyplot(y ~ counts$variableNum,
                  xlab = text("Number of Variables Kept", lab.size), ylab = text(ylab, lab.size),
                  scales = list(x=scale, y=scale),
                  type = "p", pch=point.shape, cex=point.size/bp, col=color)
    p1 = plotter(counts$sampleNum, "Sample Size Without Missing Values", "#e69f00")
    p2 = if (!all(is.na(counts$targetMean))) plotter(counts$targetMean, sprintf("Mean Value of %s",target), "#56b4e9")
    multiplot(p1,p2,cols=2)

    return(invisible(counts))
}

dprime = function(hit, fa, miss, cr, adjusted=TRUE) {
    # Ratios
    hr = hit / (hit+miss)
    far = fa / (fa+cr)
    correct = (hit+cr)/(hit+miss+fa+cr)

    # Parametric Indices ------------------------------------------------------
    # Adjusted ratios (Hautus 1995): 0.5 is added to the hits and false alarms, 1 to the number of trials.
    # Advocates of the loglinear approach recommend using it regardless of whether or not extreme rates are obtained.
    zhr = stats::qnorm(if (adjusted) (hit+0.5) / (hit+miss+1) else hr)
    zfar = stats::qnorm(if (adjusted) (fa+0.5) / (fa+cr+1) else far)
    dprime = zhr - zfar
    beta = exp(-zhr * zhr / 2 + zfar * zfar / 2)
    # criterion c
    c = -(zhr + zfar) / 2
    # normalized c prime
    cprime = c/dprime

    # Non-Parametric Indices ------------------------------------------------------
    a = 1 / 2 + ((hr - far) * (1 + hr - far) / (4 * hr * (1 - far)))
    b = 1 / 2 - ((far - hr) * (1 + far - hr) / (4 * far * (1 - hr)))
    a[far > hr] = b[far > hr]
    a[far == hr] = .5
    bppd = ((1 - hr) * (1 - far) - hr * far) / ((1 - hr) * (1 - far) + hr * far)

    return(list(dprime = dprime, beta = beta, c = c, cprime = cprime, hr = hr, far = far, correct = correct, aprime = a, bppd = bppd))
}

#' signal detection theory: d', beta, c and other indices from hits and false alarms
#' @param hit number of hits, one number or a vector with one for each subject
#' @param fa number of false alarms
#' @param miss number of misses
#' @param cr number of correct rejections
#' @param adjusted whether to use the adjustment of Hautus (1995), so that a hit rate of 1 or a false alarm rate of 0 does not give infinite values. It is applied to all values, not only to extreme ones, and affects only dprime, beta, c, cprime. See more below and \href{https://stats.stackexchange.com/questions/134779}{stackexchange}
#' @return a data frame with a row for each subject:
#' (aprime and bppd are the nonparametric versions of dprime and beta, which do not depend on assumptions about distributions)
#' \describe{
#'  \item{hr}{hit rate, calculated with raw data, the unadjusted one returned}
#'  \item{far}{false alarm rate, the unadjusted one returned}
#'  \item{correct}{correct = (Hits + CR)/(Hits+Misses+FA+CR) , but it cannot disentangle the two components, ie, discriminability and bias (The major contribution of SDT to psychology is the separation of these two). Intuitively, the best subject maximizes H (and thus minimizes the Miss rate) and minimizes F (and thus maximizes the Correct Rejection rate); hit rate H = hit / (hit+miss); false alarm rate F = FA / (FA + CR); targets = hit + miss; distractors= fa + cr.}
#'  \item{dprime (d')}{The sensitivity, discriminability index. Reflects the mean/peak distance (in standard deviation unit) between the signal and noise distributions (d' = z(H) - z(F), other sensitivity measures include a transform other than z, or even no transform at all). The larger the difference between H and F, the better the subject's sensitivity. A value of 0 indicates an inability to distinguish signals from noise, whereas larger values indicate a correspondingly greater ability to distinguish signals from noise. Negative d' values indicate *below chance* (F > H) performance due to response confusion (responding yes when intending to respond no, and vice versa), misunderstanding the task or other (unknown) factors. Though Z values can have any real value, normally distributed ones are between -2 and 2 about 95 percent of the time. SDT states that d' is unaffected by response bias (i.e., is a pure measure of sensitivity) if two assumptions are met regarding the decision variable: (1) The signal and noise distributions are both normal, and (2) the signal and noise distributions have the same standard deviation. We call these the d' assumptions. If either assumption is violated, d' will vary with response bias. Because of this, some researchers prefer to use nonparametric measures of sensitivity. The most popular is A'. }
#'  \item{beta}{The decision bias, response bias, bias/criterion. Use of this measure assumes that responses are based on a likelihood ratio. Suppose the decision variable achieves a value of x on a given trial. The numerator for the ratio is the likelihood of obtaining x on a signal trial (i.e., the height of the signal distribution at x), whereas the denominator for the ratio is the likelihood of obtaining x on a noise trial (i.e., the height of the noise distribution at x). Formula is exp(-(zH-zF) x (zH+zF)/2). When subjects favor neither the yes response nor the no response, beta=1. Values less than 1 signify a bias toward responding yes (liberal), whereas values of beta greater than 1 signify a bias toward the no (conservative) response. Because beta is based on a ratio, the natural logarithm of beta is often analyzed in place of beta itself. This script gives beta, not ln(beta).}
#'  \item{aprime (A')}{Non-parametric estimate of discriminability. A' typically ranges from .5, which indicates that signals cannot be distinguished from noise, to 1, which corresponds to perfect performance. Values less than .5 may arise from sampling error or response confusion; the minimum possible value is 0.}
#'  \item{bppd (B''D)}{Non-parametric estimate of bias. B''D ranges from -1 (extreme bias in favor of yes/liberal responses) to 1 (extreme bias in favor of no/conservative responses). A value of 0 signifies no response bias.}
#'  \item{c}{Another index of bias, criterion c. c is defined as the distance (the number/unit of standard deviations) between the criterion and the neutral/midpoint point between these two distributions, where neither response is favored (beta=1). If the criterion is located at this point, c has a value of 0. Negative values of c signify a bias toward responding yes (the criterion lies to the left of the neutral point), whereas positive values signify a bias toward the no response (the criterion lies to the right of the neutral point). One advantage of c is that it is unaffected by changes in d', whereas beta is not.}
#'  \item{cprime}{Normalized c, which is c/dprime}
#'  }
#'
#' Note that for d', beta, c, cprime, adjustments for extreme values are made following the loglinear recommendations of Hautus (1995). These extreme values are particularly likely to arise when signals differ markedly from noise, few trials are presented (so that sampling error is large), or subjects adopt extremely liberal or conservative criteria (as might occur if, for example, the consequences of a false alarm are severe). Advocates of this loglinear approach recommend using it regardless of whether or not extreme rates are obtained.
#' @examples
#' hit <- 9
#' fa <- 2
#' miss <- 1
#' cr <- 7
#'
#' indices <- ez.dprime(hit, fa, miss, cr)
#'
#'
#' df <- data.frame(Participant = c("A", "B", "C"),
#'     hit = c(1, 2, 5), miss = c(9, 8, 5),
#'     fa = c(6, 8, 1), cr = c(4, 2, 9))
#'
#' indices <- ez.dprime(hit=df$hit,
#'     fa=df$fa,
#'     miss=df$miss,
#'     cr=df$cr,
#'     adjusted=FALSE)
#' @author Jerry modified from \href{https://dominiquemakowski.github.io/}{Dominique Makowski}. See Pallier (2002) for the algorithms, Stanislaw & Todorov (1999) for a good tutorial.
#' @export
ez.dprime = function(hit, fa, miss, cr, adjusted=TRUE){
    if (length(hit)>1){
        # Vectorize accepts SIMPLIFY, but even though dprime() returns a data.frame
        # Vectorized function still returns a list
        # so I deal with list and convert it to a data frame
        myfun = Vectorize(dprime)
        result = myfun(hit, fa, miss, cr, adjusted)
        # return a data frame
        result = data.frame(t(result))
        # convert each column to numeric from list inherited from Vectorize
        result[] = lapply(result,unlist)
        result[] = lapply(result,.nan2na)
    } else {
        # return a data frame
        result = dprime(hit, fa, miss, cr, adjusted)
        result = data.frame(lapply(result,.nan2na))
    }
    return(result)
}

#' Cohen's d from the numbers of a t test, eg, in an article or in the output of SPSS
#' @details What is given decides which formula is used. r means that the data are paired.
#' \tabular{ll}{
#'  two independent groups \tab \cr
#'  \code{t, n1, n2} \tab \code{t*sqrt(1/n1+1/n2)}\cr
#'  \code{m1, s1, n1, m2, s2, n2} \tab \code{(m1-m2)/sp}, where sp is the pooled standard deviation\cr
#'  paired data \tab \cr
#'  \code{t, n, r} \tab \code{t*sqrt(2*(1-r)/n)}\cr
#'  \code{m12, s12, r} \tab \code{m12/s12*sqrt(2*(1-r))}\cr
#'  \code{m1, s1, m2, s2, r} \tab the same, with \code{m12=m1-m2} and \code{s12=sqrt(s1^2+s2^2-2*r*s1*s2)}\cr
#' }
#' For paired data there are several kinds of d. This one is d_rm, which can be compared with the d of independent groups.
#' It is not d_z, which is t/sqrt(n). Say in a report which one it is.
#' @param t t of the test. For independent groups the one that assumes equal variances, not Welch's t, which \code{\link{t.test}} gives by default
#' @param n1,n2 number of subjects in each group
#' @param m1,m2 mean of each group or measure
#' @param s1,s2 standard deviation of each group or measure
#' @param n number of pairs, which is df + 1 of the test
#' @param m12,s12 mean and standard deviation of the differences (in SPSS, table Paired Samples Test)
#' @param r correlation between the two measures (in SPSS, table Paired Samples Correlations), see note
#' @return d, invisibly
#' @note If r is unknown: with m1, s1, m2, s2, r=0 gives the difference divided by the average standard deviation (the root of the mean variance).
#' With t or m12, r=0 would give a d that is too large if r is positive. If s1, s2 and s12 are known, r=(s1^2+s2^2-s12^2)/(2*s1*s2).
#' @examples
#' # two independent groups
#' ez.esd(t=2.5, n1=20, n2=20)                       # 0.79
#' ez.esd(m1=10, s1=2, n1=20, m2=8, s2=2.5, n2=22)   # 0.88
#' # paired data
#' ez.esd(t=2.5, n=20, r=.5)                         # 0.56
#' ez.esd(m12=1.5, s12=3, r=.5)                      # 0.50
#' ez.esd(m1=10, s1=2, m2=8, s2=2.5, r=.5)           # 0.87
#' @references Dunlap et al. (1996). Meta-analysis of experiments with matched groups or repeated measures designs. Psychological Methods, 1, 170-177.
#' \cr Lakens (2013) compares the kinds of d: https://doi.org/10.3389/fpsyg.2013.00863
#' \cr Calculator with the same formula for paired data: https://www.psychometrica.de/effect_size.html
#' @export
# internal note: in the case of ancova, use adjusted means??
ez.esd = function(t=NULL, n1=NULL, n2=NULL, m1=NULL, s1=NULL, m2=NULL, s2=NULL, n=NULL, m12=NULL, s12=NULL, r=NULL) {
    given = mget(names(formals(ez.esd)), envir=environment()); given = names(.compact(given))
    has = function(...) setequal(given, c(...))
    if (!is.null(r) && any(abs(r)>1, na.rm=TRUE)) stop('r must be from -1 to 1')
    paired = function(m12, s12) m12/s12*sqrt(2*(1-r))
    d = if (has('t','n1','n2')) t*sqrt(1/n1+1/n2)
        else if (has('m1','s1','n1','m2','s2','n2')) (m1-m2)/sqrt(((n1-1)*s1^2+(n2-1)*s2^2)/(n1+n2-2))
        # t = m12/(s12/sqrt(n))
        else if (has('t','n','r')) paired(t, sqrt(n))
        else if (has('m12','s12','r')) paired(m12, s12)
        else if (has('m1','s1','m2','s2','r')) paired(m1-m2, sqrt(s1^2+s2^2-2*r*s1*s2))
        else stop(sprintf('cannot calculate d from %s. Give one of these:\n%s', if (length(given)) toString(given) else 'nothing',
            'independent groups: t, n1, n2 / m1, s1, n1, m2, s2, n2\npaired data: t, n, r / m12, s12, r / m1, s1, m2, s2, r'))

    cat(sprintf("d = %0.2f", d), "\n", sep = "")
    cat('d [0.20 0.50) = small, [0.50 0.80) = medium, [0.80 ) = large. The sign of d is arbitrary.\n')
    return(invisible(d))
}

#' @rdname ez.esd
#' @export
ez.cohend = ez.esd

#' count how often articles are cited in PubMed, for a list of titles from EndNote
#' @param path xml file exported from EndNote, with correct titles of the articles
#' @param out.file Excel file for the results. NULL=the same name as path, with xlsx instead of xml
#' @param index which titles in the file to look up, eg, 1:10. NULL=all
#' @return a data frame, invisibly, that is also saved in out.file
#' @note pmcrefcount is the number of articles in pubmed known to cite it (mostly from pubmed central), so it is lower than in Google Scholar
#' \cr TitleMatch 0 means that the article is not found. The most similar one is shown to check, without its citations
#' \cr The titles are sent to PubMed.
#' @examples
#' \dontrun{
#' ez.citen("my_articles.xml")
#' }
#' @export
ez.citen = function(path,out.file=NULL,index=NULL){

    if (is.null(out.file)){
        out.file=gsub('xml$','xlsx',path,perl=TRUE)
    }
    # https://cran.r-project.org/web/packages/rentrez/vignettes/rentrez_tutorial.html
    # https://www.ncbi.nlm.nih.gov/books/NBK25501/
    # https://www.stat.berkeley.edu/~statcur/Workshop2/Presentations/XML.pdf

    bibs = XML::xmlParse(file = path)
    nodes = XML::getNodeSet(bibs,"//title")
    titles = XML::xmlSApply(nodes,XML::xmlValue)

    # compare titles without case, punctuation and the html tags that pubmed keeps, eg, <i>
    simple = function(s) tolower(gsub('\\W','',gsub('</?\\w+>|&lt;/?\\w+&gt;|&amp;','',s,perl=TRUE),perl=TRUE))

    fields = c("sortpubdate", "pmcrefcount", "sortfirstauthor", "lastauthor", "fulljournalname", "title")
    pubmedcites = function(title){
        # title = "Dissociating Normal Aging from Alzheimer's Disease: A View from Cognitive Neuroscience"
        result = list("sortpubdate"="", "pmcrefcount"=NA_real_, "sortfirstauthor"="", "lastauthor"="", "fulljournalname"="", "title"="")
        match = FALSE
        # punctuation has a meaning in a search
        words = trimws(gsub('[^[:alnum:]]+',' ',title))
        ids = if (words=='') NULL else rentrez::entrez_search(db="pubmed", retmax=50, sort="relevance", term=paste0(words,'[Title]'))$ids
        if (length(ids)>0) {
            found = rentrez::entrez_summary(db="pubmed", id=ids, always_return_list=TRUE)
            same = which(vapply(found, function(f) simple(f$title)==simple(title), TRUE))
            match = length(same)>0
            if (length(same)>1) ez.pprint(sprintf('%d articles have this title, the first is used: %s',length(same),title),'red')
            best = if (match) same[[1]] else 1
            for (field in setdiff(fields,'pmcrefcount')) result[[field]] = paste(found[[best]][[field]],collapse='')
            # count the citing articles, because pmcrefcount of pubmed is the length of the reference list of the article itself
            # no count for another article that is only similar
            if (match) result$pmcrefcount = length(rentrez::entrez_link(dbfrom="pubmed", db="pubmed", linkname="pubmed_pubmed_citedin", id=ids[best])$links$pubmed_pubmed_citedin)
        }
        result$OriginalTitle = title
        result$RetrievedDate = ez.moment()
        result$TitleMatch = as.numeric(match)
        return(as.data.frame(result))
    }

    if (!is.null(index)) titles=titles[index]
    if (length(titles)==0) stop('no titles in ', path)
    results = do.call(rbind, lapply(titles, pubmedcites))
    results$ID = seq.int(nrow(results))
    results = dplyr::arrange(results,dplyr::desc(pmcrefcount))

    ez.savex(results,path=out.file,filter=TRUE)
    return(invisible(results))
}

#' correlation table for a publication, with stars, means and standard deviations
#' @details Pearson correlations, missing values are left out for each pair of columns.
#' \cr *** p < .001, ** p < .01, * p < .05
#' @param df a data frame
#' @param path Excel file to save the table in. NULL=do not save
#' @return a data frame, invisibly: the correlations below the diagonal, and mean (SD) in the last column
#' @examples
#' print(ez.corrmatrix(mtcars[1:4], path=NULL))
#' @seealso \code{\link{ez.r}}, \code{\link{ez.corrmap}}
#' @export
ez.corrmatrix = function(df,path='CorrMatrix.xlsx'){
    # https://stackoverflow.com/a/56902023/2292993
    corstarsl = function(d){
        x = .cor.matrix(d)
        corr = Hmisc::rcorr(x)
        R = corr$r
        p = corr$P

        mystars = ifelse(p < .001, "***", ifelse(p < .01, "** ", ifelse(p < .05, "* ", " ")))
        mystars[is.na(p)] = ""

        R = format(round2(cbind(rep(-1.11, ncol(x)), R), 2))[,-1]
        # remove leading 0, such that 0.34 -> .34
        R = gsub("^(\\s*[+|-]?)0\\.", "\\1.", R)

        Rnew = matrix(paste(R, mystars, sep=""), ncol=ncol(x))
        diag(Rnew) = paste(diag(R), " ", sep="")
        rownames(Rnew) = colnames(x)
        colnames(Rnew) = paste(colnames(x), "", sep="")

        Rnew = as.matrix(Rnew)
        Rnew[upper.tri(Rnew, diag = TRUE)] = ""
        diag(Rnew) = "--"
        Rnew = as.data.frame(Rnew)

        Rnew = cbind(Rnew[1:length(Rnew)-1])
        return(Rnew)
    }
    out=corstarsl(df)
    meansd = function(v){
        m=sprintf('%.2f',round2(mean(v,na.rm=TRUE),2))
        s=sprintf('%.2f',round2(sd(v,na.rm=TRUE),2))
        return(ez.sprintf("{m} ({s})"))
    }
    out['Mean (SD)'] = apply(.cor.matrix(df),2,meansd)
    if (!is.null(path)) ez.savex(out,path,row.names=TRUE)
    return(invisible(out))
}

# numeric matrix for correlations. Factors and text by their values, eg "10", or by the order of their levels
.cor.matrix = function(x) {
    if (!is.data.frame(x)) return(data.matrix(x))
    data.matrix(.each.col(x, NULL, function(v) if (is.factor(v) || is.character(v)) as.vector(ez.2value(v)) else v))
}
