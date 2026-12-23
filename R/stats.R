# p values, correlation, tables, effect sizes, d prime, citations, sample size

#' round2 always round half up (R's native round/sprintf may round .055 -> .05); vectorized
#' @param x a number or a vector of numbers
#' @param digits number of digits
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

p.apa = function(p,prefix=0,pe=FALSE,digits=3){
    if (is.na(p)) {return(NA_character_)}
    # drop the leading 0: 0.05 -> .05
    no0 = function(x) gsub("^(\\s*[+|-]?)0\\.", "\\1.", x)
    fixed = function(d) no0(sprintf('%.*f',d,round2(p,d)))
    exponential = sprintf('%.*e',digits,p)

    if (prefix==-1) {
        return(as.character(cut(p, c(-Inf,.0001,.001,.01,.05,Inf), c('****','***','**','*','ns'), right=FALSE)))
    }
    if (prefix==9) {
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

    if (prefix==2) return(paste('p',sign,value))
    if (prefix==1 | sign=='<') return(paste(sign,value))
    return(value)
}

#' format p value according to apa for report
#' @param p numeric vector
#' @param prefix -1,0,1,2,9
#' @param pe affects only p < .0001 or < .001. if T, would be sth like 3.14e-04; otherwise < .0001 or < .001
#' @param digits 3 or 2 decimal places
#' @return character vector prefix -1 (****,***,**,*,ns); 0 (< .0001, < .001, .003, .2); 1 (< .0001, < .001, = .003, = .02); 2 (p < .0001, < .001, p = .003, p = .02); 9 (.2e if <.001, raw value--ignore pe=T/F)
#' @export
ez.p.apa = Vectorize(p.apa)

#' compare two vectors, two dataframes
#' @param x a vector or a data frame
#' @param y the vector or data frame to compare it with
#' @param value T/F, print out setdiff results
#' @param ... passed to \code{\link[dplyr]{union}}, \code{\link[dplyr]{intersect}}, \code{\link[dplyr]{setdiff}}
#' @note nrow() for data frame, length() for vector. union/intersect remove duplication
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

#' setdiff2(x,y)=setdiff(y,x)
#' @param x a vector or a data frame
#' @param y a vector or a data frame
#' @param ... passed to \code{\link[dplyr]{setdiff}}
#' @export
setdiff2 = function(x, y, ...) {
    return(dplyr::setdiff(y,x,...))
}

#' standard error of mean
#' @param x a vector
#' @param ... not used
#' @note
#' \cr na will be omitted before calculation, the formula is sqrt(var(x,na.rm=TRUE)/length(na.omit(x))) (equivalent to sd(x,na.rm=TRUE)/sqrt(length(na.omit(x))))
#' \cr
#' \cr \code{\link[stats]{sd}}, standard deviation (sigma or sd, s) is simply the (positive) square root of the variance (sigma^2, or s^2), \code{\link[stats]{var}}. Both sd(), var() use denominator n - 1, which gives an unbiased estimator of the (co)variance for i.i.d. observations.
#' \cr
#' \cr se = sd/sqrt(n). see https://www.statsdirect.com/help/basic_descriptive_statistics/standard_deviation.htm
#' \cr
#' \cr I wrote ez.se, ez.sd = \code{\link[stats]{sd}}
#' \cr
#' \cr\cr For zscore, (x-mean(x,na.rm=T))/sd(x,na.rm=T), or use \code{\link{ez.scale}}(x,center=TRUE,scale=TRUE) demean: ez.scale(x,center=TRUE,scale=FALSE). (ez.scale() auto NA ignored/returned in place. )
#' \cr z-scores indeed have a mean of zero and a standard deviation of 1. Other than that, however, z-scores follow the exact same distribution as original scores. That is, standardizing scores doesn't make their distribution more or less "normal" in any way.
#' see https://www.spss-tutorials.com/z-scores-what-and-why/
#' @export
ez.se = function(x) {
    # http://stackoverflow.com/a/7220087/2292993
    sqrt(var(x,na.rm=TRUE)/length(na.omit(x)))
}

#' @rdname ez.se
#' @export
ez.sd = function(...) stats::sd(...)

#' r correlation
#' @param x df or matrix
#' @param col col included for calculation, ignored if x is not a df
#' @param cor.method "pearson" or "spearman"
#' @param print2scr print attention message, if NA present in r matrix; no effect if there is no NA
#' @return r matrix
#' @note underlying uses \code{\link[Hmisc]{rcorr}}, which uses pairwise deletion. Pairs with fewer than 2 non-missing values, or too small variance, have the r values set to NA
#' \cr In the r matrix you get, you may get some NAs in the marix without warning)
#' @export
ez.r = function(x,col=NULL,cor.method="pearson",print2scr=TRUE) {
    if (is.data.frame(x) & !is.null(col)) {
        col=(ez.selcol(x,col))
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

#' table xy
#' @description (df, x, y) or (x, y), \code{\link[gmodels]{CrossTable}},  auto convert/reset factor
#' \cr ez.table2 input could be one, two, or more varibles/cols
#' @param df a data frame, or a vector (then x is the second vector)
#' @param x column name for the rows
#' @param y column name for the columns
#' @param prop.r show row proportions
#' @param prop.c show column proportions
#' @param prop.t show proportions of the total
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
#' @param dnn names of the row and column, c('row','col')
#' @param ... passed to \code{\link[gmodels]{CrossTable}}
#' @examples
#' # dnn=c('row','col')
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

#' freq table
#' @description freq table, df followed by col names (df, col1, col2, col3), or vector, factor (eg, x,y,z), auto convert/reset factor
#' \cr ez.table output is more beautiful, but must be two varibles/cols
#' \cr result table can be further passed to prop.table(), addmargins(), addmargins(prop.table())
#' @param x,... df followed by col names (df, col1, col2, col3), or vector, factor (eg, x,y,z)
#' @param dnn c('col','row')
#' @param exclude values to use in the exclude argument of factor when interpreting non-factor objects. could be NULL to include NA
#' @param row.vars    a vector of integers giving the numbers of the variables, or a character vector giving the names of the variables to be used for the rows of the flat contingency table.
#' @param col.vars    a vector of integers giving the numbers of the variables, or a character vector giving the names of the variables to be used for the columns of the flat contingency table.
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

#' maximize np by checking recursively various variable combinations (PCA trick)
#' @param df a data frame
#' @param target a single outcome var, will calculate its mean in each completed subsamples
#' @param fixed vars you must have remained. (does not matter if it includes target or not)
#' @param point.size size of the points
#' @param point.shape shape of the points, see \code{\link[graphics]{pch}}
#' @param lab.size font size of the axis titles
#' @param text.size font size of the axis texts
#' @return a new data frame
#' @export
ez.maxnp = function(df,target=NULL,fixed=NULL,point.size=10,point.shape=16,lab.size=18,text.size=16) {
    if (!is.null(target)) {target=ez.selcol(df,target); df %<>% ez.move(sprintf('%s first',target))}
    if (!is.null(fixed)) {fixed = ez.selcol(df,fixed); fixed = dplyr::setdiff(fixed,target)}

    # c() works even if target=NULL
    df01 = dplyr::select(df, -dplyr::any_of(c(target,fixed)))

    # df01: 0s and 1s without target, fix, completed vars, zeroVars for PCA
    df01[] = lapply(df01, function(v) as.numeric(!is.na(v)))

    # get rid of constant 1, for scale and proper pca solution
    # according to my test, if constant 1 into pca, you cannot scale and pca seems strange:
    # the constant var get loading of 0, in the middle of positive and negative laodings
    completedVars = ez.selcol(df01, which(colSums(df01) == nrow(df01)))
    zeroVars  = ez.selcol(df01, which(colSums(df01) == 0))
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

#' computes Signal Detection Theory indices (percent of correct, d', beta, A', B''D, c, c')
#' @param hit Number of hits.
#' @param fa Number of false alarms.
#' @param miss Number of misses.
#' @param cr Number of correct rejections.
#' @param adjusted Should it use the Hautus (1995) adjustments for extreme values (hit rate of 1 and false alarm rate of 0). Note: only affects dprime, beta, c, cprime; all other results have nothing to do with adjustment. This script adjusts both extreme and non-extreme values when adjusted = T. See for more the following notes and \href{https://stats.stackexchange.com/questions/134779}{stackexchange}
#' @return Returns a data frame:
#' (summary: aprime, bppd are nonparametric version of dprime, beta, nonparemetric not subjective to assumptions/extreme values)
#' \itemize{
#'  \item{\strong{hr}: }{hit rate, calculated with raw data, the unadjusted one returned}
#'  \item{\strong{far}: }{false alarm rate, the unadjusted one returned}
#'  \item{\strong{correct}: }{correct = (Hits + CR)/(Hits+Misses+FA+CR) , but it cannot disentangle the two components, ie, discriminability and bias (The major contribution of SDT to psychology is the separation of these two). Intuitively, the best subject maximizes H (and thus minimizes the Miss rate) and minimizes F (and thus maximizes the Correct Rejection rate); hit rate H = hit / (hit+miss); false alarm rate F = FA / (FA + CR); targets = hit + miss; distractors= fa + cr.}
#'  \item{\strong{dprime (d')}: }{The sensitivity, discriminability index. Reflects the mean/peak distance (in standard deviation unit) between the signal and noise distributions (d' = z(H) - z(F), other sensitivity measures include a transform other than z, or even no transform at all). The larger the difference between H and F, the better the subject's sensitivity. A value of 0 indicates an inability to distinguish signals from noise, whereas larger values indicate a correspondingly greater ability to distinguish signals from noise. Negative d' values indicate *below chance* (F > H) performance due to response confusion (responding yes when intending to respond no, and vice versa), misunderstanding the task or other (unknown) factors. Though Z values can have any real value, normally distributed ones are between -2 and 2 about 95 percent of the time. SDT states that d' is unaffected by response bias (i.e., is a pure measure of sensitivity) if two assumptions are met regarding the decision variable: (1) The signal and noise distributions are both normal, and (2) the signal and noise distributions have the same standard deviation. We call these the d' assumptions. If either assumption is violated, d' will vary with response bias. Because of this, some researchers prefer to use nonparametric measures of sensitivity. The most popular is A'. }
#'  \item{\strong{beta}: }{The decision bias, response bias, bias/criterion. Use of this measure assumes that responses are based on a likelihood ratio. Suppose the decision variable achieves a value of x on a given trial. The numerator for the ratio is the likelihood of obtaining x on a signal trial (i.e., the height of the signal distribution at x), whereas the denominator for the ratio is the likelihood of obtaining x on a noise trial (i.e., the height of the noise distribution at x). Formula is exp(-(zH-zF) x (zH+zF)/2). When subjects favor neither the yes response nor the no response, beta=1. Values less than 1 signify a bias toward responding yes (liberal), whereas values of beta greater than 1 signify a bias toward the no (conservative) response. Because beta is based on a ratio, the natural logarithm of beta is often analyzed in place of beta itself. This script gives beta, not ln(beta).}
#'  \item{\strong{aprime (A')}: }{Non-parametric estimate of discriminability. A' typically ranges from .5, which indicates that signals cannot be distinguished from noise, to 1, which corresponds to perfect performance. Values less than .5 may arise from sampling error or response confusion; the minimum possible value is 0.}
#'  \item{\strong{bppd (B''D)}: }{Non-parametric estimate of bias. B''D ranges from -1 (extreme bias in favor of yes/liberal responses) to 1 (extreme bias in favor of no/conservative responses). A value of 0 signifies no response bias.}
#'  \item{\strong{c}: }{Another index of bias, criterion c. c is defined as the distance (the number/unit of standard deviations) between the criterion and the neutral/midpoint point between these two distributions, where neither response is favored (beta=1). If the criterion is located at this point, c has a value of 0. Negative values of c signify a bias toward responding yes (the criterion lies to the left of the neutral point), whereas positive values signify a bias toward the no response (the criterion lies to the right of the neutral point). One advantage of c is that it is unaffected by changes in d', whereas beta is not.}
#'  \item{\strong{cprime}: }{Normalized c, which is c/dprime}
#'  }
#'
#'
#' Note that for d', beta, c, cprime, adjustement for extreme values are made following the loglinear recommandations of Hautus (1995). These extreme values are particularly likely to arise when signals differ markedly from noise, few trials are presented (so that sampling error is large), or subjects adopt extremely liberal or conservative criteria (as might occur if, for example, the consequences of a false alarm are severe). Advocates of this loglinear approach recommend using it regardless of whether or not extreme rates are obtained. This script adjusts both extreme and non-extreme values when adjusted = T.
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
        result[] = lapply(result,ez.nan2na)
    } else {
        # return a data frame
        result = dprime(hit, fa, miss, cr, adjusted)
        result = data.frame(result)
    }
    return(result)
}

.report.d = function(d) {
    output = sprintf("d = %0.2f", d)
    cat(output, "\n", sep = "")
    cat('d [0.20 0.50) = small, [0.50 0.80) = medium, [0.80 ) = large. The sign of d is arbitrary.\n')
    return(invisible(d))
}

#' calculate effect size
#' @param m1 mean
#' @param s1 standard deviation
#' @param n1 numbers/subjects/samples group 1
#' @param m2 mean
#' @param s2 standard deviation
#' @param n2 numbers/subjects/samples group 2
#' @return invisible
#' @export
# internal note: in the case of ancova, use adjusted means??
ez.es.t.independent.msn = function(m1,s1,n1,m2,s2,n2) {
    # simply sd weighted by sample size
    s_pooled = sqrt( (((n1-1)*s1*s1)+((n2-1)*s2*s2)) / (n1+n2-2) )
    d = (m1-m2)/s_pooled

    .report.d(d)
}

#' calculate effect size
#' @param t t (equal variances assumed in SPSS), numbers/subjects/samples group 1 and 2
#' @param n1 number of subjects in group 1
#' @param n2 number of subjects in group 2
#' @return invisible
#' @export
# internal note: in the case of ancova, use adjusted means??
ez.es.t.independent.tn = function(t,n1,n2) {
    # this formula could be derived from t formula for independent t-test
    # equivalently sqrt((n1+n2)/(n1*n2))
    d = t*( sqrt((1/n1+1/n2)) )

    .report.d(d)
}

#' calculate effect size
#' @param t t for paired samples t test, available in SPSS paired samples Test output table
#' @param n number of pairs, in SPSS paired samples Test output table, n=df+1
#' @param r correlation, In case, the correlation is unknown, please fill in 0.
#' @return invisible
#' @note formula from Dunlap 1996: Meta-analysis of experiments with matched groups or repeated measures designs. And notes from Section 5 https://www.psychometrica.de/effect_size.html
#' @export
# internal note: in the case of ancova, use adjusted means??
ez.es.t.paired.tnr = function(t,n,r) {
    d = t*sqrt( 2.0*(1.0-r)/n )

    .report.d(d)
}

#' calculate effect size
#' @param m12 the mean of differences that equals the difference of means (m1-m2), available in SPSS paired samples Test output table
#' @param s12 the standard deviation of the difference score, available in SPSS paired samples Test output table
#' @param r correlation, In case, the correlation is unknown, please fill in 0.
#' @return invisible
#' @export
# internal note: in the case of ancova, use adjusted means??
ez.es.t.paired.m12s12r = function(m12,s12,r) {
    # derive the following formulas, based on t = m12/se12 = m12/(s12/sqrt(n)), therefore
    # d = t*sqrt(2.0*(1.0-r)/n) = ( m12/(s12/sqrt(n)) ) * sqrt(2.0*(1.0-r)/n) = m12*sqrt(2*(1-r))/s12
    d = m12*sqrt(2*(1-r))/s12

    .report.d(d)
}

#' calculate effect size
#' @param m1 mean
#' @param s1 standard deviation
#' @param m2 mean
#' @param s2 standard deviation
#' @param r correlation, In case, the correlation is unknown, please fill in 0.
#' @return invisible
#' @export
# internal note: in the case of ancova, use adjusted means??
ez.es.t.paired.msr = function(m1,s1,m2,s2,r) {
    s12 = sqrt( s1*s1 + s2*s2 - 2*r*s1*s2 )
    m12 = m1 - m2
    d = m12*sqrt(2*(1-r))/s12

    .report.d(d)
}

#' retrieve article citation numbers from pubmed
#' @param file EndNote library file, contains exported articles with correct titles
#' @param out.file an excel file to store the results, if not provided, same base name as file
#' @param index 1:10, same syntax titles[index] to choose a subset of titles in file to process, NULL=all
#' @return invisible, save an excel file with results
#' @note pmcrefcount is the number of articles in pubmed known to cite it (mostly from pubmed central), so it is lower than in Google Scholar
#' \cr TitleMatch 0 means that the article is not found. The most similar one is shown to check, without its citations
#' @export
ez.citen = function(file,out.file=NULL,index=NULL){

    if (is.null(out.file)){
        out.file=gsub('xml$','xlsx',file,perl=TRUE)
    }
    # https://cran.r-project.org/web/packages/rentrez/vignettes/rentrez_tutorial.html
    # https://www.ncbi.nlm.nih.gov/books/NBK25501/
    # https://www.stat.berkeley.edu/~statcur/Workshop2/Presentations/XML.pdf

    bibs = XML::xmlParse(file = file)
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
    if (length(titles)==0) stop('no titles in ', file)
    results = do.call(rbind, lapply(titles, pubmedcites))
    results$ID = seq.int(nrow(results))
    results = dplyr::arrange(results,dplyr::desc(pmcrefcount))

    ez.savex(results,file=out.file,filter=TRUE)
    return(invisible(results))
}

#' calculate correlation matrix (for publication)
#' @param df data frame
#' @param file if not NULL, save matrix to an excel file
#' @return invisible, save an excel file with results
#' @note *** p < .001, ** p < .01, * < .05
#' @export
ez.corrmatrix = function(df,file='CorrMatrix.xlsx'){
    # https://stackoverflow.com/a/56902023/2292993
    corstarsl = function(d){
        x = .cor.matrix(d)
        corr = Hmisc::rcorr(x)
        R = corr$r
        p = corr$P

        mystars = ifelse(p < .001, "***", ifelse(p < .01, "** ", ifelse(p < .05, "* ", " ")))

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
    if (!is.null(file)) ez.savex(out,file,row.names=TRUE)
    return(invisible(out))
}

# numeric matrix for correlations. Factors and text by their values, eg "10", or by the order of their levels
.cor.matrix = function(x) {
    if (!is.data.frame(x)) return(data.matrix(x))
    data.matrix(.each.col(x, NULL, function(v) if (is.factor(v) || is.character(v)) as.vector(ez.2value(v)) else v))
}
