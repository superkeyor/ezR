# outliers, scaling, residuals, Box-Cox

#' univariate outlier cleanup
#' @param x a data frame or a vector
#' @param col passed to \code{\link{ez.selcol}}. colwise processing
#' \cr        if x is a data frame, col specified, process that col only.
#' \cr        if x is a data frame, col unspecified (i.e., NULL default), process all cols
#' \cr        if x is not a data frame, col is ignored
#' \cr        could be multiple cols
#' @param method z score, mad, or IQR (John Tukey)
#' @param cutoff abs(x) > cutoff will be treated as outliers. Default/auto values (i.e. if NA):
#' \cr z 95% of values fall within 1.96, qnorm(0.025,lower.tail=F), or 3
#' \cr mad 2.5, which is the standard recommendation, or 5.2
#' \cr iqr 1.5
#' \cr if multiple values specified, use the first one (an exception is hack=T, during which method and cutoff same length or scalar)
#' @param fillout how to process outlier, fill with na, mean, median (columnwise for data frame), or
#' null --> remove outlier (only for vector or df with single col specified, auto switch to na if otherwise)
#' @param hack call mapply to try all method and cutoff (same length or scalar, ie, different methods with
#' corresponding cutoff, or same method with different cutoff).
#' @param plot boxplot and hist before and after outlier processing.
#' @param na.rm leave out NA when the cutoff is calculated
#' @param print2scr print what is done
#' @return a new data frame or vector. If hack=T, returns nothings
#' @note univariate outlier approach
#' The Z-score method relies on the mean and standard deviation of a group of data to measure central
#' tendency and dispersion. This is troublesome, because the mean and standard deviation are highly
#' affected by outliers – they are not robust. In fact, the skewing that outliers bring is one of the
#' biggest reasons for finding and removing outliers from a dataset!
#' Another drawback of the Z-score method is that it behaves strangely in small datasets – in fact,
#' the Z-score method will never detect an outlier if the dataset has fewer than 12 items in it.
#' \cr
#' \cr
#' Median absolute deviation, modified z-score. The median and MAD are robust measures of central tendency and dispersion, respectively.
#' \cr
#' \cr
#' Interquartile range method is that, like the modified Z-score method, it uses a robust measure of dispersion.
#' \cr
#' @examples
#' set.seed(1234)
#' x = rnorm(10)
#' iris %>% ez.outlier(1,fillout='na',plot=T,hack=T,method=c('mad'),cutoff=c(1,3,2))
#' iris %>% ez.outlier(1,fillout='null',plot=T,hack=T,method=c('z','mad','iqr'),cutoff=c(3,5,1.5))
#' iris %>% ez.outlier(1,fillout='null',plot=T,hack=T,method=c('z','mad','iqr'),cutoff=NA)
#' @export
ez.outlier = function(x, col=NULL, method=c('z','mad','iqr'), cutoff=NA, fillout=c('null','na','mean','median'), hack=FALSE, plot=FALSE, na.rm=TRUE, print2scr=TRUE) {
    # https://datascienceplus.com/rscript/outlier.R
    # https://cran.r-project.org/web/packages/outliers/index.html
    # https://rpubs.com/hauselin/outliersDetect
    args = .args(ez.outlier, environment())
    if (hack==TRUE){
        # every method with every cutoff
        # cutoff could not be NULL, use NA, because length(NULL)=0, but length(NA)=1
        mapply(function(m,co) .again(ez.outlier,args,method=m,cutoff=co,hack=FALSE),method,cutoff)
        ez.print('Hack done! No actual data returned.')
        return(invisible(NULL))
    }
    method = match.arg(method); cutoff = cutoff[1]; fillout = fillout[1]

    if (is.data.frame(x)) {
        col = ez.selcol(x,col)
        if (length(col)>1 & fillout=='null') {
            ez.pprint('I do not know how to remove univariate outliers in multiple cols. fillout: null --> na ...','red')
            fillout='na'
        } else if (fillout=='null') {
            # an internal workaround for data frame with single col passed in
            fillout='todropna'
        }
        old = x
        x[col] = lapply(col, function(name) .again(ez.outlier,args,x=x[[name]],col=name,method=method,cutoff=cutoff,fillout=fillout))
        # remove only the outliers, not the rows that were NA before
        if (fillout=='todropna') x = dplyr::filter(x, !!(is.na(old[[col]]) | !is.na(x[[col]])))
        return(invisible(x))
    }

    if (is.na(cutoff)) cutoff = c(z=3,mad=2.5,iqr=1.5)[[method]]
    if (method=='mad' && mad(x,na.rm=na.rm) %in% 0) ez.pprint('MAD is 0 (more than half of the values are the same): every other value counts as outlier','red')
    outlier = switch(method,
        z = abs((x-mean(x,na.rm=na.rm))/sd(x,na.rm=na.rm)) > cutoff,
        mad = abs((x-median(x,na.rm=na.rm))/mad(x,na.rm=na.rm)) > cutoff,
        # https://stackoverflow.com/a/4788102/2292993
        iqr = {
            q = quantile(x,c(.25,.75),na.rm=na.rm,names=FALSE)
            x > q[2]+(q[2]-q[1])*cutoff | x < q[1]-(q[2]-q[1])*cutoff
        }) %in% TRUE
    result = if (fillout=='null') x[!outlier] else replace(x, outlier, switch(fillout, mean=mean(x,na.rm=na.rm), median=median(x,na.rm=na.rm), NA))
    if (print2scr) {
        ez.pprint(sprintf('%s%5s(%.2f): %3d outliers found and %s.', if (is.null(col)) '' else sprintf('%-15s ',toString(col)),
            toupper(method), cutoff, sum(outlier), if (fillout %in% c('null','todropna')) 'REMOVED' else 'REPLACED'))
    }

    if (plot){
        # oma is margin for the whole
        # mar controls margin size for individual plot it goes c(bottom, left, top, right)
        opar = par(mfrow=c(2, 2), oma=c(0,0,1.5,0), mar = c(2,2,1.5,0.5))
        on.exit(par(opar))
        both = function(v, main) {
            boxplot(v, main=main)
            hist(v, main=main, xlab=NULL, ylab=NULL)
        }
        both(x, sprintf("With outliers (n=%d)",length(x)))
        both(result, sprintf("Without outliers (n=%d)",sum(!outlier)))
        title(sprintf("%s Outlier Check: %s(%.2f)",toString(col), toupper(method), cutoff), outer=TRUE)
    }
    return(invisible(result))
}

#' z score, scale, NA ignored & returned in place
#' @param x a data frame or a vector
#' @param col passed to \code{\link{ez.selcol}}
#' \cr        if x is a data frame, col specified, process that col only.
#' \cr        if x is a data frame, col unspecified (i.e., NULL default), process all cols
#' \cr        if x is not a data frame, col is ignored
#' \cr        could be multiple cols
#' @param center subtract the mean
#' @param scale divide by the standard deviation
#' @return a new data frame or vector
#' @note
#' similar to base::scale, but no special scale attributes
#' alias: \code{\link{ez.z}} and \code{\link{ez.scale}}
#' @seealso \code{\link{ez.se}} \code{\link{ez.sd}}
#' @export
ez.scale = function(x, col=NULL, center = TRUE, scale = TRUE) {
    .each.col(x, col, function(e) {
        if (!is.numeric(e)) stop("input x must be numeric")
        as.vector(base::scale(e,center=center,scale=scale))
    })
}

#' @rdname ez.scale
#' @export
ez.z = ez.scale

#' (z) residual
#' @param model a fitted model
#' @param method 1=scale(resid), 2=resid (unstandarized), 3=stats::rstandard
#' @note according to jerry's test, \code{\link[stats]{rstandard}} and \code{\link[MASS]{stdres}} give the same results, both of which are slightly different from (but very close to, highly correlated with) method 1
#' \cr SPSS linear regression->save->residuals (menu)
#' \cr r z score of resid or residuals = SPSS z score of unstandardized residual
#' \cr r resid or residuals = SPSS unstandardized residual
#' \cr r stats::rstandard = MASS::stdres = SPSS studentized residual
#' \cr \href{https://stackoverflow.com/q/40062482/2292993}{https://stackoverflow.com/q/40062482/2292993}
#' @export
ez.zresid = function(model,method=1) {
    switch(method, as.vector(scale(resid(model),center=TRUE,scale=TRUE)), resid(model), stats::rstandard(model))
}

#' residualize variable, returning it changed in-place (i.e under its original column name)
#' @param df a data frame
#' @param col  a single var or a vector of var names to regress out covar
#' @param covar covariates, one or more than one covar
#' @param model 'lm', 'lmrob' (MM-type Estimators, robustbase), 'lmRob' (automatically chooses, robust), 'rlm' (MASS)
#' @param scale  unstandarize or standardize residual
#' @param ... additional param passed to the specified model
#' @return dataframe with col residualized in place (i.e under its original column name). If covar have NA, then that row for col will be NA.
#' @export
ez.zresidize = function(df,col,covar,model='lm',scale=TRUE,...){
    df = data.frame(df)
    covar = ez.selcol(df,covar)
    for (col in unlist(lapply(col, function(v) ez.selcol(df,v)))){
        m = .fit.lm(.formula(col,covar), df, model, ...)
        # can only use resid, robust lms do not support stats::rstandard
        tmp = resid(m)
        if (scale) tmp = as.vector(scale(tmp,center=TRUE,scale=TRUE))
        lost = sum(is.na(tmp)) - sum(is.na(df[[col]]))
        if (lost>0) ez.pprint(sprintf('%d cases of column %s lost due to missing covariates', lost, col))
        df[[col]] = tmp
    } # end for
    return(df)
}

#' box-cox power transformation \href{https://drive.google.com/file/d/1tsXLgRSq_svd-hvA02XmXSJmPX6SCbvf/view}{GDoc Note}
#' @param x a data frame or a vector
#' @param col passed to \code{\link{ez.selcol}}
#' \cr        if x is a data frame, col specified, process that col only.
#' \cr        if x is a data frame, col unspecified (i.e., NULL default), process all cols
#' \cr        if x is not a data frame, col is ignored
#' \cr        could be multiple cols
#' @param na.rm rm na from y,x (pairwise), if not, NA stays as is. applicable only if y is a vector.
#' @param plot boxcox plot. applicable only when there is an actual transformation
#' @param print2scr print out transformation parameters
#' @param force T = transform regardless, or F = only if needed, ie, if lambda = 1 (no transformation) is rejected with p < .05.
#' @param method "boxcox" is \code{out = car::bcPower(y, lambda=lambda.in.use, jacobian.adjusted = FALSE, gamma=NULL)} for all positive, \code{out = car::bcnPower(y, lambda=lambda.in.use, jacobian.adjusted = FALSE, gamma=gamma)} for any non-positive--ie, zero or negative.
#' \cr
#' \cr The selection between \code{\link[car]{bcPower}} and \code{\link[car]{bcnPower}} is done automatically by this function.
#' \cr
#' \cr Where \code{\link[car]{bcPower}} is: ((x+gamma)^(lambda)-1)/lambda if lambda not 0; log(x+gamma) if lambda 0. Here gamma NULL means 0.
#' \cr
#' \cr \code{\link[car]{bcnPower}} is: ((0.5 * (x + sqrt(x^2 + gamma^2)))^lambda - 1)/lambda if lambda not 0; log(0.5 * (x + sqrt(x^2 + gamma^2))) if lambda 0. This bcnPower is Hawkins and Weisberg (2017). While allowing for the transformed data to be interpreted similarly to the interpretation of Box-Cox
#' transformed, it is much less biased than by setting the parameter gamma to be non-zero in the Box-Cox family.
#' \cr
#' \cr
#' "modified.tukey" \code{out = car::basicPower(y,lambda=lambda.in.use, gamma=NULL); if (lambda.in.use<0) out = -1*out}.
#' \cr
#' \cr Where \code{\link[car]{basicPower}} is: x^lambda if lambda not 0; log(x) if lambda 0
#' \cr
#' \cr Because neither tukey or modified tukey could handle zero or negative input, this function will auto force switch to \code{\link[car]{bcnPower}}
#' \cr Therefore, both "tukey" and "boxcox" methods here keep the ordering.
#' @param precise use rounded lambda, one of c(0, 0.33, -0.33, 0.5, -0.5, 1, -1, 2, -2) or raw/calculated lambda
#' @param ... not used
#' @return transformed y, or original y if no transformation occurs.
#' @note Box and Cox (1964) \code{\link[car]{bcPower}} and modified tukey \code{\link[car]{basicPower}} can only deal with non-negative responses. Also consider applying z standardization to boxcox-transformed data.
#' \cr lambda is a tuning parameter that can be optimized in a way that the distribution of the transformed data has the largest similarity to a normal distribution. There are several proposals to optimize lambda.
#' \cr The Box-Cox-transformed values do not guarantee normality although the data should be less skewed and should have less extreme values than before transformation.
#' \cr Some research (Zwiener et al, 2014, PLOS ONE) pointed out that z Standardization of covariates leads to better prediction performance independent of the underlying transformation used (eg., raw, log, boxcox)
#' \cr see also \code{\link[MASS]{boxcox}}
#' @export
ez.boxcox = function (x, col=NULL, na.rm = FALSE, plot = TRUE, print2scr = TRUE,
    force = TRUE, method = c('boxcox','modified.tukey'), precise = c('rounded','raw'), ...) {
    method = match.arg(method); precise = match.arg(precise)
    if (is.data.frame(x)) {
        args = .args(ez.boxcox, environment(), ...)
        cols = ez.selcol(x,col)
        x[cols] = lapply(cols, function(name) .again(ez.boxcox,args,x=x[[name]],col=name,na.rm=FALSE))
        return(invisible(x))
    }

    if (!is.numeric(x)) stop("y must be numeric")
    if (na.rm) x = x[!is.na(x)]
    if (any((x <= 0) %in% TRUE)) {
        ez.pprint(sprintf('zero or negative value exists, switching method from %s to boxcox bcnPower...', if (method=='boxcox') 'boxcox bcPower' else 'modified tukey'))
        method = 'boxcox'
    }
    bc = .boxcox(x,col)
    if (!force && !bc$needed) {
        # no transformation
        if (print2scr) cat('Done! No transformation actually applied\n')
        return(invisible(x))
    }

    lambda = if (precise=='raw') bc$lambda.raw else bc$lambda
    # car rounds to 1 (no transformation) if the confidence interval of lambda is very wide, eg because of outliers
    if (precise=='rounded' && bc$p.lambda<.001) ez.pprint(sprintf('The rounded lambda %.2f fits badly, consider precise="raw" (%f) and check for outliers.',lambda,bc$lambda.raw),'red')
    if (method=='boxcox') {
        out = bc$power(lambda)
        done = if (bc$family=='bcnPower') sprintf('Box-Cox with negatives transformations (car::bcnPower): lambda %f, gamma = %f',lambda,bc$gamma) else
            sprintf('Box-Cox transformations (car::bcPower): lambda %f',lambda)
    } else {
        # modified tukey to keep ordering
        out = car::basicPower(x,lambda=lambda, gamma=NULL) * (if (lambda<0) -1 else 1)
        done = sprintf(if (lambda<0) 'Modified Tukey transformation (-1*car::basicPower), lambda %f' else 'Tukey transformation (car::basicPower), lambda %f',lambda)
    }
    if (print2scr) cat(bc$text, 'Done! ', done, '\n', sep='')

    if (plot) {
        old.par = par(no.readonly = TRUE)
        on.exit(par(old.par))
        graphics::layout(matrix(c(1,2,0,0,2,3), 3))
        par(oma=c(0,0,0,0), mar = c(4,2,0.5,0.5))
        .hist.mean(x)
        bc$draw()
        .hist.mean(out)
    }
    return(invisible(out))
}

# estimates the Box-Cox transformation of y. Returns the values and two functions: power(lambda) transforms y, draw() plots the likelihood
.boxcox = function(y, col=NULL) {
    # powerTransform: Finding Univariate or Multivariate Power Transformations
    # "bcPower" for the default for the Box-Cox power family
    # "bcnPower" for a two-parameter modification of the Box-Cox family that allows (a few) negative responses (Hawkins and Weisberg (2017))
    #        while allowing for the transformed data to be interpreted similarly to the interpretation of Box- Cox transformed values.
    #        essentially estimate/add a number to y to make it positive
    # "yjPower" family (Yeo and Johnson(2000)), another modifiation of the Box-Cox family that allows a few negative values.
    #       not use
    #       Because of the unusual constraints on the powers for positive and negative data, this transformation is not used very often, as results are difficult to interpret
    # If the "object" argument is of class "lm" or "lmerMod", the Box-Cox procedure is applied to the conditional distribution of the response given the predictors.
    family = if (any((y <= 0) %in% TRUE)) "bcnPower" else "bcPower"
    bc = suppressWarnings(car::powerTransform(y ~ 1, family = family))
    sbc = suppressWarnings(summary(bc))
    # lambda, p.lambda are for rounded lambda
    lambda.raw = sbc$result[[1]]; lambda = sbc$result[[2]]
    # not pval, which is text (NA as a number if very small)
    test = function(lambda) {tt = car::testTransform(bc,lambda=lambda); stats::pchisq(tt$LRT,tt$df,lower.tail=FALSE)}
    p.lambda = test(lambda)
    gamma = if (is.null(sbc$result.gamma)) NA else sbc$result.gamma[[1]]
    text = sprintf('Box-Cox%s: lambda.raw = %f, lambda = %.2f, p.lambda = %f, gamma = %f, n = %d\n', if (is.null(col)) '' else sprintf(' (%s)',col), lambda.raw, lambda, p.lambda, gamma, sum(!is.na(y)))
    power = function(lambda) {
        if (family=='bcnPower') car::bcnPower(y, lambda=lambda, jacobian.adjusted = FALSE, gamma=gamma)
        else car::bcPower(y, lambda=lambda, jacobian.adjusted = FALSE, gamma=NULL)
    }
    draw = function() car::boxCox(y ~ 1, family = family,
        xlab = as.expression(substitute(variable*lambda~"(raw)"~"="~lambda.raw.value*", "~lambda~"="~lambda.value*", "~italic(p)~"="~p.lambda.value*", "~gamma~"="~gamma.value*", "~italic(n)~"="~n.value,
            list(variable=if (is.null(col)) "" else sprintf("%s: ",col),
                lambda.value=sprintf("%.2f",lambda),
                p.lambda.value=sprintf("%f",p.lambda),
                gamma.value=sprintf("%f",gamma),
                lambda.raw.value=sprintf("%f",lambda.raw),
                n.value=sprintf("%d",sum(!is.na(y)))
                ))))
    list(family=family, lambda.raw=lambda.raw, lambda=lambda, p.lambda=p.lambda, gamma=gamma, text=text, needed=test(1)<.05, power=power, draw=draw)
}
