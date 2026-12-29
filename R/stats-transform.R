# outliers, scaling, residuals, Box-Cox

#' find outliers in each variable, and remove or replace them
#' @param x a data frame or a vector
#' @param col the columns if x is a data frame, evaluated by \code{\link{ez.colsel}}. NULL=all columns. Each one is checked on its own
#' @param method how to measure the distance from the middle:
#' \cr 'z': from the mean, in standard deviations
#' \cr 'mad': from the median, in median absolute deviations (modified z score)
#' \cr 'iqr': beyond the quartiles, in interquartile ranges (John Tukey, as in a boxplot)
#' @param cutoff a value with a larger distance is an outlier. NA=3 for z, 2.5 for mad, 1.5 for iqr.
#' Others in use are 1.96 for z (95\% of the values are within), and 5.2 for mad
#' @param fillout what to do with outliers:
#' \cr 'null' (default): remove them, so that a vector gets shorter, and a data frame loses these rows. With several columns, 'na' is used instead
#' \cr 'na', 'mean', 'median': replace them, with the mean or median of the column
#' @param hack TRUE tries several methods and cutoffs and only prints (and plots) what each one finds. method and cutoff then have the same length, or one of them is a single value
#' @param plot boxplot and histogram, with and without the outliers
#' @param na.rm leave out NA when the cutoff is calculated
#' @param print2scr print how many outliers are found
#' @return a new data frame or vector, invisibly. Nothing if hack=TRUE
#' @note The mean and standard deviation of the z score method are themselves strongly affected by outliers. In small samples it misses them:
#' the largest possible z is (n-1)/sqrt(n), so with the cutoff 3 it never finds one among 10 or fewer values.
#' \cr The median, the MAD and the interquartile range are robust, which means that outliers hardly change them.
#' @examples
#' x = c(1:10, 100)
#' ez.outlier(x)                                  # z finds none in this small sample
#' ez.outlier(x, method='mad')                    # 100 is removed
#' print(ez.outlier(x, method='mad', fillout='na'))
#' d = ez.outlier(iris, 'Sepal.Width', method='iqr', plot=TRUE)
#' # compare methods, without changing the data
#' ez.outlier(iris, 1, hack=TRUE, method=c('z','mad','iqr'))
#' ez.outlier(iris, 1, hack=TRUE, method='mad', cutoff=c(1,3,2))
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
        col = ez.colsel(x,col)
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
        both(x, sprintf("With outliers (n=%d)",sum(!is.na(x))))
        both(result, sprintf("Without outliers (n=%d)",sum(!is.na(x) & !outlier)))
        title(sprintf("%s Outlier Check: %s(%.2f)",toString(col), toupper(method), cutoff), outer=TRUE)
    }
    return(invisible(result))
}

#' z scores: subtract the mean and divide by the standard deviation
#' @details Missing values are ignored and stay NA. Unlike \code{\link{scale}}, the result is a plain vector or data frame. It keeps the variable label, not the value labels.
#' \cr z scores have a mean of 0 and a standard deviation of 1, but the shape of the distribution does not change: they are not more normal,
#' see https://www.spss-tutorials.com/z-scores-what-and-why/
#' @param x a data frame or a vector, only numbers
#' @param col the columns if x is a data frame, evaluated by \code{\link{ez.colsel}}. NULL=all columns
#' @param center subtract the mean
#' @param scale divide by the standard deviation. FALSE only subtracts the mean (demean)
#' @return a new data frame or vector
#' @examples
#' ez.z(c(1,2,3,NA))                  # -1 0 1 NA
#' ez.scale(c(1,2,4), scale=FALSE)
#' d = ez.scale(iris, 1:4)
#' @seealso \code{\link{ez.rescale01}} for a range from 0 to 1, \code{\link{ez.sd}}, \code{\link{ez.se}}
#' @export
ez.scale = function(x, col=NULL, center = TRUE, scale = TRUE) {
    .each.col(x, col, function(e) {
        if (!is.numeric(e)) stop("input x must be numeric")
        # not codes any more
        .put.labels(as.vector(base::scale(e,center=center,scale=scale)), NULL, ez.labelvar(e))
    })
}

#' @rdname ez.scale
#' @export
ez.z = ez.scale

#' residuals of a fitted model, as z scores by default
#' @param model a fitted model, eg, from lm()
#' @param method "z"=z scores of the residuals, "raw"=residuals as they are, "standard"=\code{\link[stats]{rstandard}}
#' @return a vector
#' @note The names in SPSS (linear regression, save, residuals):
#' \cr "raw" = unstandardized residual, and "z" = its z score
#' \cr "standard" = studentized residual, the same as \code{\link[MASS]{stdres}}. It is very close to "z"
#' \cr see \href{https://stackoverflow.com/q/40062482/2292993}{https://stackoverflow.com/q/40062482/2292993}
#' @examples
#' ez.zresid(lm(mpg~wt, mtcars))
#' @seealso \code{\link{ez.zresidize}}
#' @export
ez.zresid = function(model,method='z') {
    switch(.choice(method, c('z','raw','standard')), z=as.vector(scale(resid(model),center=TRUE,scale=TRUE)), raw=resid(model), standard=stats::rstandard(model))
}

#' remove the effect of covariates from variables: each becomes its residuals, under the same name
#' @param df a data frame
#' @param col the columns to change, evaluated by \code{\link{ez.colsel}}
#' @param covar one or more covariates to regress out
#' @param model 'lm', 'lmrob' (MM-type Estimators, robustbase), 'lmRob' (automatically chooses, robust), 'rlm' (MASS)
#' @param scale TRUE returns z scores of the residuals, FALSE the residuals as they are
#' @param ... passed to the function of the model
#' @return a new data frame. A row with a missing covariate has NA in col. The variable labels are kept
#' @examples
#' d = ez.zresidize(mtcars, c('mpg','hp'), 'wt')
#' @seealso \code{\link{ez.zresid}}
#' @export
ez.zresidize = function(df,col,covar,model='lm',scale=TRUE,...){
    df = data.frame(df,check.names=FALSE)
    covar = ez.colsel(df,covar)
    for (col in unlist(lapply(col, function(v) ez.colsel(df,v)))){
        m = .fit.lm(.formula(col,covar), df, model, ...)
        # can only use resid, robust lms do not support stats::rstandard
        tmp = resid(m)
        if (scale) tmp = as.vector(scale(tmp,center=TRUE,scale=TRUE))
        lost = sum(is.na(tmp)) - sum(is.na(df[[col]]))
        if (lost>0) ez.pprint(sprintf('%d cases of column %s lost due to missing covariates', lost, col))
        df[[col]] = ez.labelvar(tmp, ez.labelvar(df[[col]]))
    } # end for
    return(df)
}

#' make a skewed variable more normal with a Box-Cox power transformation
#' @details lambda, the power, is estimated so that the result is as close to a normal distribution as possible. The order of the values stays the same.
#' \cr
#' \cr Zero or negative values cannot be transformed by the usual formula. The function then uses that of Yeo and Johnson (2000) by itself,
#' \code{\link[car]{yjPower}}, whatever the method. lambda = 1 means no transformation in both.
#' \cr
#' \cr \code{\link[car]{bcPower}}: (x^lambda-1)/lambda, or log(x) if lambda is 0
#' \cr \code{\link[car]{yjPower}}: the same with x+1 instead of x for values from 0, and -(((1-x)^(2-lambda)-1)/(2-lambda)) for negative ones,
#' or -log(1-x) if lambda is 2. Because of the 1, lambda depends on the unit of x, eg, meters or centimeters
#' \cr \code{\link[car]{basicPower}}: x^lambda, or log(x) if lambda is 0
#' @param x a data frame or a vector
#' @param col the columns if x is a data frame, evaluated by \code{\link{ez.colsel}}. NULL=all columns
#' @param na.rm TRUE removes NA from a vector, FALSE keeps it. Ignored for a data frame
#' @param plot histograms before and after, and the likelihood of each lambda
#' @param print2scr print lambda and the other parameters
#' @param force TRUE always transforms, FALSE only if needed, ie, if lambda = 1 (no transformation) is rejected with p < .05
#' @param method "boxcox" (bcPower or yjPower), or "modified.tukey" (basicPower, times -1 if lambda is negative, to keep the order)
#' @param precise "rounded" uses a lambda that is easy to report, one of 0, 0.33, -0.33, 0.5, -0.5, 1, -1, 2, -2, if it is close enough. "raw" uses the calculated one
#' @param ... not used
#' @return the transformed data, invisibly, or the original data if no transformation is needed
#' @note The result is less skewed and has less extreme values, but is not always normal. Also consider z scores afterwards (\code{\link{ez.scale}}):
#' according to Zwiener et al, 2014, PLOS ONE, standardized covariates predict better, whatever the transformation.
#' \cr More in this \href{https://drive.google.com/file/d/1tsXLgRSq_svd-hvA02XmXSJmPX6SCbvf/view}{GDoc Note}
#' @examples
#' x = ez.boxcox(mtcars$hp)
#' @seealso \code{\link[MASS]{boxcox}}
#' @export
ez.boxcox = function (x, col=NULL, na.rm = FALSE, plot = TRUE, print2scr = TRUE,
    force = TRUE, method = c('boxcox','modified.tukey'), precise = c('rounded','raw'), ...) {
    method = match.arg(method); precise = match.arg(precise)
    if (is.data.frame(x)) {
        args = .args(ez.boxcox, environment(), ...)
        cols = ez.colsel(x,col)
        x[cols] = lapply(cols, function(name) .again(ez.boxcox,args,x=x[[name]],col=name,na.rm=FALSE))
        return(invisible(x))
    }

    if (!is.numeric(x)) stop("y must be numeric")
    if (na.rm) x = x[!is.na(x)]
    if (any((x <= 0) %in% TRUE)) {
        ez.pprint(sprintf('zero or negative value exists, switching method from %s to Yeo-Johnson...', if (method=='boxcox') 'boxcox' else 'modified tukey'))
        method = 'boxcox'
    }
    bc = .boxcox(x,col)
    if (!force && !bc$needed) {
        # no transformation
        if (print2scr) cat('Done! No transformation actually applied\n')
        return(invisible(x))
    }

    lambda = if (precise=='raw') bc$lambda.raw else bc$lambda
    if (method=='boxcox') {
        out = bc$power(lambda)
        done = sprintf('%s transformations (car::%s): lambda %f', bc$name, bc$family, lambda)
    } else {
        # modified tukey to keep ordering
        out = car::basicPower(x,lambda=lambda, gamma=NULL) * (if (lambda<0) -1 else 1)
        done = sprintf(if (lambda<0) 'Modified Tukey transformation (-1*car::basicPower), lambda %f' else 'Tukey transformation (car::basicPower), lambda %f',lambda)
    }
    # not codes any more
    out = .put.labels(out, NULL, ez.labelvar(x))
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
    # "yjPower" family (Yeo and Johnson(2000)), a modifiation of the Box-Cox family that allows zero and negative values.
    # "bcnPower" (Hawkins and Weisberg (2017)) also allows them, by estimating a number gamma that makes y positive, but do not use it here:
    #       its lambda=1 still bends the data, so that 96% of normal samples were said to need a transformation,
    #       and with zeros gamma is only the lower limit of the search (0.1), whatever the unit of y
    # If the "object" argument is of class "lm" or "lmerMod", the Box-Cox procedure is applied to the conditional distribution of the response given the predictors.
    family = if (any((y <= 0) %in% TRUE)) "yjPower" else "bcPower"
    name = if (family=="yjPower") "Yeo-Johnson" else "Box-Cox"
    bc = suppressWarnings(car::powerTransform(y ~ 1, family = family))
    sbc = suppressWarnings(summary(bc))
    # lambda, p.lambda are for rounded lambda
    lambda.raw = sbc$result[[1]]; lambda = sbc$result[[2]]
    # not pval, which is text (NA as a number if very small)
    test = function(lambda) {tt = car::testTransform(bc,lambda=lambda); stats::pchisq(tt$LRT,tt$df,lower.tail=FALSE)}
    p.lambda = test(lambda)
    text = sprintf('%s%s: lambda.raw = %f, lambda = %.2f, p.lambda = %f, n = %d\n', name, if (is.null(col)) '' else sprintf(' (%s)',col), lambda.raw, lambda, p.lambda, sum(!is.na(y)))
    power = function(lambda) {
        if (family=='yjPower') car::yjPower(y, lambda=lambda, jacobian.adjusted = FALSE)
        else car::bcPower(y, lambda=lambda, jacobian.adjusted = FALSE, gamma=NULL)
    }
    draw = function() car::boxCox(y ~ 1, family = family,
        xlab = as.expression(substitute(variable*lambda~"(raw)"~"="~lambda.raw.value*", "~lambda~"="~lambda.value*", "~italic(p)~"="~p.lambda.value*", "~italic(n)~"="~n.value,
            list(variable=if (is.null(col)) "" else sprintf("%s: ",col),
                lambda.value=sprintf("%.2f",lambda),
                p.lambda.value=sprintf("%f",p.lambda),
                lambda.raw.value=sprintf("%f",lambda.raw),
                n.value=sprintf("%d",sum(!is.na(y)))
                ))))
    list(family=family, name=name, lambda.raw=lambda.raw, lambda=lambda, p.lambda=p.lambda, text=text, needed=test(1)<.05, power=power, draw=draw)
}
