# anova, regression, logistic regression, Fisher test for many y and x

# y ~ x + a + b from names
.formula = function(y, ...) as.formula(paste0(y, " ~ ", paste(c(...), collapse = " + ")), env=parent.frame())

# the linear models of ez.lms, ez.scatterplot and ez.zresidize
.fit.lm = function(form, data, model, ...) {
    # na.exclude better than na.omit. extractor functions like residuals() or fitted() will pad their
    # output with NAs for the omitted cases with na.exclude, thus having an output of the same length as
    # the input variables.
    na.action = na.exclude
    .keep.seed(switch(model,
        lm = stats::lm(form,data,na.action=na.action,...),
        # MM-type Estimators
        # for some reason, robustbase::lmrob.control() cannot have see with a single value, like seed=1313
        lmrob = suppressWarnings(robustbase::lmrob(form,data,control=robustbase::lmrob.control(max.it=500,maxit.scale=500),na.action=na.action,...)),
        # lmRob function automatically chooses an appropriate algorithm to compute a final robust estimate with high breakdown point and high efficiency
        lmRob = suppressWarnings(robust::lmRob(form,data,control=robust::lmRob.control(seed=1313,mxr=500,mxf=500,mxs=500,trace=FALSE),na.action=na.action,...)),
        # increased maxit from 20, because sometimes, rlm fails
        # suppress 'rlm' failed to converge in xx steps
        rlm = suppressWarnings(MASS::rlm(form,data,maxit=500,na.action=na.action,...)),
        stop(sprintf('unknown model: %s (lm, lmrob, lmRob, rlm)',model))))
}

# p value of a term of a model fitted to residuals: the covariates that were removed also cost degrees of freedom
# p, dof: of the model of the residuals. lost: number of parameters of the covariates
.residual.p = function(p, dof, lost, terms=1) {
    if (lost==0) return(p)
    Fvalue = stats::qf(log(p), terms, dof, lower.tail=FALSE, log.p=TRUE)
    stats::pf(Fvalue*(dof-lost)/dof, terms, dof-lost, lower.tail=FALSE)
}

# number of parameters of covariates: 1 for a number, levels-1 for a factor or text
.covar.parameters = function(df, vars, covar) {
    if (!length(covar)) return(0)
    df = ez.dropna(df, c(vars,covar), print2scr=FALSE)
    qr(stats::model.matrix(.formula('',covar), df))$rank - 1
}

# tidy the matrix of per-test stats from mapply(): adjust p values, add labels and order, sort by p
.finish.tests = function(stats, df, pmethods, view, last=NULL) {
    result = data.frame(t(stats))
    result[] = lapply(result,unlist)
    # p.adjust corrects only for the tests with a non-NA p
    for (method in pmethods) result[[method]] = stats::p.adjust(result[['p']],method=method)
    ylbl = ez.label.get(df,result$y); xlbl = ez.label.get(df,result$x)
    result$ylbl = rep(if (is.null(ylbl)) '' else ylbl, length.out=nrow(result))
    result$xlbl = rep(if (is.null(xlbl)) '' else xlbl, length.out=nrow(result))
    result$orindex = seq_len(nrow(result))
    result = ez.move(result,paste(c('orindex first; ylbl after y; xlbl after x',last),collapse='; ')) %>% dplyr::arrange(p)
    if (view) {utils::View(result)}
    return(result)
}

# plot -log10(p) against an effect size (dots) or against variable names (bars)
# black dash line is bonferroni p = 0.05, grey dash line is uncorrected p = 0.05
.pvalue.plot = function(result, effect, xlab, main, point.size=10, point.shape=16, lab.size=18, text.size=16) {
    result = ez.dropna(result,'p',print2scr=FALSE)
    if (nrow(result)==0) return(NULL)
    bt = trellis.par.get("fontsize")$text ; bp = trellis.par.get("fontsize")$points
    font = function(size, ...) list(..., cex=size/bt, fontfamily=RMN)
    # p of extreme effects is rounded to 0
    logp = -log10(pmax(result$p,.Machine$double.xmin))
    lines = -log10(c(0.05/nrow(result), 0.05))
    effect = effect(result)
    args = list(logp ~ effect,
        xlab = font(lab.size, xlab), ylab = font(lab.size, "-log10(p-Value)"), main = font(lab.size+2, main),
        scales = list(x=font(text.size), y=font(text.size)),
        col = "#e69f00", ylim = c(-0.5,max(c(lines[1],logp))+0.5))
    if (is.numeric(effect)) {
        args = c(args, list(type="p", pch=point.shape, cex=point.size/bp,
            abline=list(h=lines,lty=2,lwd=2,col=c('black','darkgrey'))))
        return(do.call(lattice::xyplot, args))
    }
    args$panel = function(x,y,...){
        lattice::panel.barchart(x,y,...)
        lattice::panel.abline(h=lines[1],col.line="black",lty=2,lwd=2)
        lattice::panel.abline(h=lines[2],col.line="darkgrey",lty=2,lwd=2)
    }
    do.call(lattice::barchart, args)
}

# many y and many x: run once per item, optionally plot all in one figure, returns a named list of results
.each.test = function(items, run, plotter, plot, cols) {
    out = lapply(stats::setNames(items,items), run)
    if (plot) {
        plist = Filter(Negate(is.null), Map(plotter, out, items))
        if (is.null(cols)) cols = max(1,floor(sqrt(length(plist))))
        if (length(plist)>0) gridExtra::grid.arrange(grobs=unname(plist),ncol=cols)
    }
    return(invisible(out))
}

# y~x+a+b|z or y|x+a+b as a list of y, x, covar, by (NULL if there is none)
.parse.cmd = function(cmd) {
    parts = ez.trim(strsplit(cmd,'[~|]+')[[1]])
    x = ez.trim(strsplit(parts[2],'+',fixed=TRUE)[[1]])
    list(y=parts[1], x=x[1], covar=if (length(x)>1) x[-1], by=if (length(parts)>2) parts[length(parts)])
}

# one test: id (y, x, covar) and the values of code. If it fails: NA for these fields
.try.test = function(id, what, fields, error, code) {
    tryCatch(c(id, code), error=function(e) {
        if (error) ez.pprint(sprintf('EZ Error: %s. NA returned.', what),color='red')
        c(id, stats::setNames(rep(list(NA),length(fields)), fields))
    })
}

# description of a variable without NAs, eg, for x: uniques_drop_na.x, min.x, max.x, mean.x, sd.x
.describe = function(v, name) {
    result = if (is.numeric(v)) list(length(unique(v)), min(v), max(v), mean(v), sd(v)) else list(length(unique(v)), NA, NA, NA, NA)
    stats::setNames(result, .describe.names(name))
}

.describe.names = function(name) paste0(c('uniques_drop_na.','min.','max.','mean.','sd.'), name)

# y and x as numbers for the tests. factors with 3 or more levels are most likely not meant as numbers
# covariates with 3 or more levels stay factors (dummy coding), as numbers they would only be adjusted for a linear trend of the codes
.test.value = function(df, cols, covar=NULL) {
    for (vv in c(cols,covar)) {
        v = df[[vv]]
        many = (is.factor(v) || is.character(v)) && length(unique(v))>2
        if (many && vv %in% covar) {
            df[[vv]] = factor(v)
            next
        }
        if (many) ez.pprint(sprintf('col %s has >=3 factor levels, converting to number via ez.2value... dummy coding instead?', vv))
        df[[vv]]=ez.2value(v)
    }
    df
}

# two digits, or as many as needed to tell the means apart
.mean.text = function(avg) {
    digits = 2
    while (digits<10 && length(unique(sprintf('%.*f',digits,avg)))<length(unique(signif(avg,10)))) digits = digits+1
    sprintf('%.*f',digits,avg)
}

# the tests that worked, in the order they were asked for, with "y~x+covar" as model
.test.report = function(result, covar=NULL) {
    result = dplyr::arrange(ez.dropna(result,'p',print2scr=FALSE), orindex)
    result$model = sprintf('%s~%s', result$y, vapply(result$x, function(x) paste(c(x,covar),collapse='+'), ''))
    result
}

.plot.tests = function(result, plotter, y, x) {
    pp = plotter(result, if (length(x)==1) x else y)
    if (!is.null(pp)) print(pp)
}

#' anova or ancova 1b, aov(y~x+covar), for many y and/or many x
#' @param df a data frame, Internally go through dropna --> ez.2value(y),ez.2factor(x). A covar that is a factor or text is dummy coded
#' @param y compatible with \code{\link{ez.selcol}}, or y could be cmd from \code{\link{ez.barplot}} where not necessary to specify x, covar. y|x or y|x+covar, y~x or y~x+covar. cmd format can only handel 1 y, 1 x (and covars)
#' @param covar NULL=no covar, compatible with \code{\link{ez.selcol}}
#' @param reportF include F in the printed list of means
#' @param pmethods c('bonferroni','fdr'), type p.adjust.methods for all methods. This correction applies for all possible tests that have been/could be done.
#' @param prefix format of p, passed to \code{\link{ez.p.apa}}
#' @param ... passed to \code{\link[stats]{aov}}
#' @inheritParams ez.lms
#' @return an invisible data frame or list of data frame (if many y and many x)
#' \cr the means column in excel can be split into mulitiple columns using Data >Text to Columns
#' \cr dof: from F-statistic
#' @note In R, \code{\link[stats]{aov}} for 1- or mutiple- way (use : * syntax to include interactions--not implemented in this function yet) between anova, it takes the output from \code{\link[stats]{lm}} and returns it to us in a way that is more in keeping with a traditional ANOVA approach.
#' \cr
#' \cr \code{\link[car]{Anova}} calculates type-II or type-III analysis-of-variance tables for model objects. Also, \code{\link[stats]{anova}} analyses the result of a model, producing type I (sequential) ANOVA table.
#' \cr
#' \cr Within and mixed anova use \code{\link[nlme]{lme}}, because Repeated-measures designs have dependent data, therefore dependent residuals, which can be handled by nlme::lme
#' \cr
#' \cr Eta squared measures the proportion of the total variance in a dependent variable Y that can be accounted for by knowledge of X (ie, the membership of different groups defined by an independent variable). For one-way anova, eta squared is the same as partial eta squared, and the same as R2 (these are true only for one-way anova, not the case for ancova or two-way anova). Eta squared is analogous to R2 in lm. Both are biased and have the weakness that each adding additional variable will automatically increase the value of Eta squared or R2. Eta squared for factor1 = SSfactor1/SStotal, where SStotal = SSfactor1 + SSfactor2 + SSinteraction + SSerror
#' \cr
#' \cr Partial eta squared is a similar measure in which the effects of other independent variables and interactions are partialled out (ie, the proportion of variance that a variable explains that is not explained by other variables in the analysis). Partial Eta squared for factor1 = SSfactor1/(SSfactor1+SSerror)
#' \cr
#' \cr If covariates provided, adjusted means with SD, partial eta squared. Otherwise, raw mean SD, and (partial) eta squared. se=sd/sqrt(n)
#' \cr
#' \cr posthoc results are very close to spss output, but may have tiny differences (e.g., R .304 vs. SPSS .310)
#' @export
ez.anovas1b = function(df,y,x=NULL,covar=NULL,report=TRUE,reportF=FALSE,view=FALSE,plot=FALSE,cols=3,pmethods=c('bonferroni','fdr'),point.size=10,point.shape=16,lab.size=18,text.size=16,error=TRUE,prefix=2,pe=FALSE,...) {
    # yet another patch for cmd input
    if (grepl('[~|]',y[1],perl=TRUE)){
        cmd = .parse.cmd(y)
        y = cmd$y; x = cmd$x; if (!is.null(cmd$covar)) covar = cmd$covar
    }

    y=ez.selcol(df,y); x=ez.selcol(df,x); if (!is.null(covar)) covar=ez.selcol(df,covar)
    plotter = function(result, title) .pvalue.plot(result, function(r) r$petasq2, expression(eta[p]^2), title,point.size=point.size,point.shape=point.shape,lab.size=lab.size,text.size=text.size)

    # patch to handle multiple y, multiple x
    if (length(y)>1 & length(x)>1) {
        args = .args(ez.anovas1b, environment(), ...)
        return(.each.test(x, function(item) .again(ez.anovas1b,args,x=item,plot=FALSE), plotter, plot, cols))
    }

    # by default R use dummy coding (ie, contr.treatment), not orthogonal, not OK for type III
    # options('contrasts')
    # factory-default ones
    # options('contrasts' = c("contr.treatment", "contr.poly"))
    oldcons = options('contrasts' = c("contr.helmert", "contr.poly"))
    on.exit(options(oldcons), add=TRUE)

    getStats = function(y,x){
        original = ez.dropna(df[, c(y,x,covar), drop=FALSE],print2scr=FALSE)
        df = .test.value(ez.2factor(ez.2value(original,y),x), NULL, covar)
        form = .formula(y,x,covar)
        fields = c('p','petasq2','F','dof','MSE','lvls','means','total','counts','raw.adj.mean.sd','posthoc_tukey','uniques_drop_na.x','nlevels.x',.describe.names('y'))
        .try.test(list(y=y,x=x,covar=toString(covar)), sprintf('aov(%s)',deparse1(form)), fields, error, {
            # aov is wrapper of lm, so also accept na.action
            na.action=na.exclude
            m = aov(form,df,na.action=na.action,...)
            sm = car::Anova(m,type="III")
            effect = sm[2,]; residual = sm['Residuals',]

            n = tapply(df[[y]],df[[x]],length)
            # no covar, no adjustment
            if (is.null(covar)) {
                lvl = names(n); avg = tapply(df[[y]],df[[x]],mean); dev = tapply(df[[y]],df[[x]],sd)
            } else {
                # adjusted mean, sd
                adjusted = data.frame(effects::effect(x,m))
                # sd=se*sqrt(n)
                lvl = as.character(adjusted[[1]]); avg = adjusted$fit; dev = adjusted$se*sqrt(n)
            }
            ph = .keep.seed(summary(multcomp::glht(m, linfct=do.call(multcomp::mcp, stats::setNames(list("Tukey"),x)))))

            c(list(p=effect[["Pr(>F)"]],
                # page 523 in Discovering Stats using R 1st
                petasq2=effect[['Sum Sq']]/(effect[['Sum Sq']]+residual[['Sum Sq']]),
                F=effect[['F value']],
                dof=toString(c(effect[['Df']],residual[['Df']])),
                MSE=residual[['Sum Sq']]/residual[['Df']],
                lvls=paste0(lvl,collapse='\t'),
                means=paste0(sprintf('%s\t%s',lvl,.mean.text(avg)),collapse='\t'),
                total=sum(n),
                counts=paste0(sprintf('%s, %d',names(n),n),collapse='; '),
                raw.adj.mean.sd=paste0(sprintf('%.2f \u00b1 %.2f',avg,dev),collapse='\t'),
                posthoc_tukey=paste0('(',names(ph$test$tstat),') ', ez.p.apa(ph$test$pvalues,prefix=prefix,pe=pe),'; ',collapse=''),
                uniques_drop_na.x=length(unique(original[[x]])),
                nlevels.x=nlevels(original[[x]])),
                .describe(original[[y]],'y'))
        })
    }

    result = mapply(getStats,y=y,x=x,USE.NAMES=FALSE)
    result = .finish.tests(result,df,pmethods,view,last='raw.adj.mean.sd, posthoc_tukey last')

    r = .test.report(result,covar)
    if (report & nrow(r)>0) {
        show = function(...) ez.pprint(sprintf(...),color='cyan')
        p0 = ez.p.apa(r$p,prefix=0,pe=pe)
        show(paste0('levels: %s\n','aov(%s): %s\t%s'), r$lvls, r$model, r$raw.adj.mean.sd, if (reportF) sprintf('%.2f\t%s',r$F,p0) else p0)
        show('Tukey: %s', r$posthoc_tukey)
        show(' Data available for %d participants (%s).', r$total, r$counts)
        # https://stackoverflow.com/a/13353595/2292993
        show('aov(%s): F(%s) = %.2f, MSE = %.2f, %s, %s = %s', r$model, r$dof, r$F, r$MSE, ez.p.apa(r$p,prefix=prefix,pe=pe),
            if (is.null(covar)) 'etasq2' else 'partial etasq2', sub('^0','',sprintf("%.2f", r$petasq2)))
    }

    if (plot) .plot.tests(result,plotter,y,x)
    return(invisible(result))
}

#' lm(y~x+covar), for many y and/or many x
#' @param df a data frame. Internally go through dropna --> ez.2value --> scale
#' \cr because of this, this function is not friendly to factors with 3 or more levels, although the default lm can handel factors nicely (yet complicatedly--eg, not easy to test significance)
#' \cr by design, ez.2value to convert factors with 2 levels, such as sex, this generates the same results as lm by default, see note and example below for more
#' \cr scale to get standarized beta as effect size for comparison across different variables
#' @param y compatible with \code{\link{ez.selcol}}, or y could be cmd from \code{\link{ez.scatterplot}} where not necessary to specify x, covar, by. y~x+covar|\{1,4\}by. cmd format can only handel 1 y, 1 x
#' @param x compatible with \code{\link{ez.selcol}}
#' @param covar NULL=no covar, compatible with \code{\link{ez.selcol}}. A covar that is a factor or text with 3 or more levels is dummy coded
#' @param by NULL. if specified with a factor col, do the model on all subjects, and groups in that col separately. In this case returns a list of result data frame
#' @param report print results (in APA format)
#' @param model vector c('lm', 'lmrob', 'lmRob', 'rlm'), robustbase::lmrob--MM-type Estimators; robust::lmRob--automatically chooses an appropriate algorithm. one or more, 'lm' will always be included internally, even if not specified
#' @param view call View(result)
#' @param plot T/F, the black dash line is bonferroni p = 0.05 (again for tests only with a non-NA p values), the grey black dash is uncorrected p = 0.05
#' @param pmethods c('bonferroni','fdr'), type p.adjust.methods for all methods. This correction is based on the total number of tests that successfully generate p values
#' @param cols number of columns for multiplot. NULL=auto calculate
#' @param point.size size of the points
#' @param point.shape shape of the points, see \code{\link[graphics]{pch}}
#' @param lab.size font size of the axis titles
#' @param text.size font size of the axis texts
#' @param error whether show error message when error occurs (also result will have an empty row when error occurs)
#' @param pe print the exact p in scientific notation when it is very small, eg, 3.14e-04 instead of < .001
#' @param ... additional parameters to the specified model. if more than one model specified, ... may not be OK for all models, because diff models have diff parameters
#' @return an invisible data frame or list of data frame (if many y and many x)
#' \cr beta: standardized beta coefficients (simple or multiple regression) are the estimates resulting from a regression analysis that have been standardized
#' \cr so that the variances of dependent and independent variables are 1.
#' \cr Therefore, standardized coefficients refer to how many standard deviations a dependent variable will change,
#' \cr per standard deviation increase in the predictor variable.
#' \cr For simple regression (1 y ~ 1 x), the value of the standardized coefficient (beta) equals the correlation coefficient (r) (beta=r).
#' \cr For multiple regression (with covar), the value of the standardized coefficient (beta) is close to semi-partial correlation
#' \cr According to jerry testing, scale() or not for x,y or covar, does not change p values for predictors, although intercept would differ
#' \cr
#' \cr dof: from F-statistic
#' \cr residualization: say, y ~ x + a + b, first x ~ a + b is residualized and then y ~ x (ie, semi-partial). If no covar, y ~ x, although labelled residualized in result data frame, actually non-residualized, because nothing to residualize
#' \cr as far as semi-partial concerned, y ~ x + a + b, x ~ y + a + b are two different models. ppcor::spcor.test(iris[,1],iris[,2],iris[,c(3,4)]) != ppcor::spcor.test(iris[,2],iris[,1],iris[,c(3,4)])
#' \cr but for partial correlation, partial(y,x) is the same as partial(x,y), ppcor::pcor.test(iris[,1],iris[,2],iris[,c(3,4)]) = ppcor::pcor.test(iris[,2],iris[,1],iris[,c(3,4)])
#' \cr On a related note, y ~ x + a + b, generates the same results as y ~ b + a + x (the order does not matter).
#' \cr For coding purpose, I put x as x, and (a,b) as cov. stdbeta, p returned refer to x in MLR (multiple linear regression), values referring to a,b were discarded during the process.
#' \cr
#' \cr ++++++++++!!!important note!!!++++++++++
#' \cr "n"           | "n.lmrob"           | "n.lmRob"           | "n.rlm"
#' \cr "stdbeta"     | "stdbeta.lmrob"     | "stdbeta.lmRob"     | "stdbeta.rlm"
#' \cr "p"           | "p.lmrob"           | "p.lmRob"           | "p.rlm"
#' \cr "r2"          | "r2.lmrob"          | "r2.lmRob"          | "r2.rlm" (NA)
#' \cr "r.spartial"  | "r.spartial.lmrob"  | "r.spartial.lmRob"  | "r.spartial.rlm" (NA)
#' \cr "p.spartial"  | "p.spartial.lmrob"  | "p.spartial.lmRob"  | "p.spartial.rlm"
#' \cr "r.partial"   | "r.partial.lmrob"   | "r.partial.lmRob"   | "r.partial.rlm" (NA)
#' \cr "p.partial"   | "p.partial.lmrob"   | "p.partial.lmRob"   | "p.partial.rlm"
#' \cr
#' \cr Summary: The absolute value of the semipartial correlation of X with Y is always less than or equal to that of the partial correlation of X with Y.
#' \cr p (MLR) = p.partial = ppcor::pcor.test
#' \cr p.spartial = ppcor::spcor.test
#' \cr both count the covariates in the degrees of freedom (n - 2 - number of covariate parameters)
#' \cr
#' \cr the stdbeta, p(.lm), p.lmrob etc in result data frame refer to stdbeta, p value for x in MLR, which are plotted when plot=T. the bestp is also selected based on this p value
#' \cr
#' \cr According to my own demo (see examples iris), MLR p is the same as p values from ppcor::pcor.test and SPSS Analyze->Correlate->Partial! A manual calculation with correlation(y.residual, x.residual) gives the same partial r, but its p value is a bit too small, because it does not know about the covariates.
#' \cr
#' \cr the r.spartial, p.spartial refers to semi-partial correlation (r.spartial and p.spartial are the same as in ppcor::spcor.test).
#' \cr
#' \cr no column named r, r(.lm), r.lmrob etc in the result data frame
#' \cr r2.rlm or r.spartial.rlm are NA, but p values are available, because I do not know how to get them from rlm yet
#' \cr
#' @note To keep consistent with other R functions (eg, lm which converts numeric/non-numeric factor to values starting from 0), set start.at=0 in ez.2value(), then factor(1:2)->c(0,1), factor(c('girl','boy'))->c(1,0) # the level order is boy,girl
#' \cr in lm() the coding (0,1) vs.(1,2) does not affect slope, but changes intercept (but a coding from 1,2->1,3 would change slope--interval difference matters)
#' @examples
#' y=ez.zresidize(iris,'Sepal.Length','Petal.Width',scale=F)
#' x=ez.zresidize(iris,'Sepal.Width','Petal.Width',scale=F)
#' z=data.frame(Sepal.Length=y$Sepal.Length,Sepal.Width=x$Sepal.Width)
#' ez.lms(z,'Sepal.Length','Sepal.Width')
#' ppcor::pcor.test(iris$Sepal.Length,iris$Sepal.Width,iris$Petal.Width)
#' ppcor::spcor.test(iris$Sepal.Length,iris$Sepal.Width,iris$Petal.Width)
#'
#' y = c(1,2,3,4,5,6)
#' x = c(2,4,15,20,25,36)
#' z=factor(c('m','m','m','f','f','f'))
#'
#' lm(y~x+z) %>% summary
#' lm(y~x+ez.2value(z)) %>% summary
#' lm(y~x+ez.2value(z,start.at=2)) %>% summary
#' # same beta, p but diff Intercept
#'
#'
#' y = c(1,2,3,4,5,6)
#' x = c(2,4,15,20,25,36)
#' f=factor(c('m','m','u','u','f','f'))
#' lm(y~x+f) %>% summary
#' lm(y~x+ez.2value(f)) %>% summary
#' lm(y~x+ez.2value(f,start.at=2)) %>% summary
#' # the first is diff from the rest, changes p value
#'
#'
#' y = c(1,2,3,4,5,6)
#' x = c(2,4,15,20,25,36)
#' z=c(0,0,0,1,1,1)
#' zz=c(-1,-1,-1,1,1,1)
#' zzz=c(-3,-3,-3,1,1,1)
#' lm(y~x+z) %>% summary
#' lm(y~x+scale(z)) %>% summary
#' lm(y~x+zz) %>% summary
#' lm(y~x+zzz) %>% summary()
#' # again, scale and different coding strategy only change intercept and beta(beta?, that is the purpose!), but not p
#' @export
ez.lms = function(df,y,x,covar=NULL,by=NULL,report=TRUE,model=c('lm', 'lmrob', 'lmRob', 'rlm'),view=FALSE,plot=FALSE,pmethods=c('bonferroni','fdr'),cols=3,point.size=10,point.shape=16,lab.size=18,text.size=16,error=TRUE,pe=FALSE,...) {
    # yet another patch for cmd input
    if (grepl('~',y[1],fixed=TRUE)){
        cmd = .parse.cmd(y)
        y = cmd$y; x = cmd$x
        if (!is.null(cmd$covar)) covar = cmd$covar
        if (!is.null(cmd$by)) by = cmd$by
    }

    y=ez.selcol(df,y); x=ez.selcol(df,x); if (!is.null(covar)) covar=ez.selcol(df,covar); if (!is.null(by)) by=ez.selcol(df,by)
    args = .args(ez.lms, environment(), ...)

    # another patch to handle by groups
    if (!is.null(by)){
        # for all and for groups, assuming no factor level named ALL
        tmp = df; tmp[[by]] = factor('ALL'); df = base::rbind(tmp,df)
        groups = ez.factorelevel(df[[by]])
        ez.print( sprintf('%s ...', toString(levels(groups))) )
        return(invisible(lapply(base::split(df,groups,drop=TRUE), function(group) .again(ez.lms,args,df=group,by=NULL))))
    }

    model = unique(c('lm',model)) # always include lm
    plotter = function(result, title) .pvalue.plot(result, function(r) r$stdbeta, "Standardized Coefficient", title,point.size=point.size,point.shape=point.shape,lab.size=lab.size,text.size=text.size)

    # patch to handle multiple y, multiple x
    if (length(y)>1 & length(x)>1) {
        return(.each.test(y, function(item) .again(ez.lms,args,y=item,plot=FALSE), plotter, plot, cols))
    }

    # these depend on the model
    values = c('n','dof','r2','stdbeta','p','r.spartial','p.spartial','r.partial','p.partial')

    # one model, df is already scaled and without NA
    fit = function(model,y,x,covar,df) {
        form = .formula(y,x,covar)
        .try.test(list(), sprintf('%s(%s)',model,deparse1(form)), values, error, suppressWarnings({
            m = .fit.lm(form,df,model,...)
            sm = summary(m)
            # I have seen people use the anova thing which might be for the whole model (kinda F test)
            # For individual predictor, use the p value from summary() --I think, jerry
            # coef(m) the same as sm$coefficients
            stdbeta = sm$coefficients[2,1]
            if (model=='rlm') {
                # https://stats.stackexchange.com/a/205615/100493
                p = sfsmisc::f.robftest(m,var=x)$p.value  # var Either their names or their indices
                dof = sm$df[2]
            } else {
                p = sm$coefficients[2,4]
                dof = m$df.residual
            }
            # for rlm, r2 and r are NA
            r2 = as.numeric(if (is.null(sm$r.squared)) NA else sm$r.squared)

            # residualized
            if (is.null(covar)) {
                spartial = partial = list(r=sign(stdbeta)*sqrt(r2), p=p)
            } else {
                residized = function(vars) {
                    result = fit(model, y, x, NULL, ez.zresidize(df, vars, covar, model=model, scale=TRUE))
                    list(r=result$r.partial, p=.residual.p(result$p.partial, result$dof, result$dof-dof))
                }
                # this is semi-partial (residualize x) as would be done in multiple regression
                spartial = residized(x)
                partial = residized(c(y,x))
            }
            # n: better than m$df.residual + 2 (2 is X + 1), not considering covariates
            list(n=nrow(m$model), dof=dof, r2=r2, stdbeta=stdbeta, p=p, r.spartial=spartial$r, p.spartial=spartial$p, r.partial=partial$r, p.partial=partial$p)
        }))
    }

    getStats = function(y,x){
        # drop na before scale, although all lm models below deal with na.action
        # https://stats.stackexchange.com/a/11028/100493
        # default, if not specified, na.action from options('na.action')
        # otherwise scale results would be different
        # if covar NULL, c() auto gets rid of it
        original = .test.value(ez.dropna(df[, c(y,x,covar), drop=FALSE],print2scr=FALSE), c(y,x), covar)
        fits = lapply(stats::setNames(model,model), fit, y=y, x=x, covar=covar, df=.each.col(original, NULL, function(v) if (is.factor(v)) v else ez.scale(v)))
        p = vapply(fits, function(f) as.numeric(f$p), 0)
        out = c(list(y=y, x=x, covar=toString(covar), bestp=if (all(is.na(p))) NA_character_ else names(which.min(p))),
            .describe(original[[x]],'x'), .describe(original[[y]],'y'))
        # columns p, p.lmrob, ...
        for (m in model) for (value in values) out[[paste0(value,if (m!='lm') paste0('.',m))]] = fits[[m]][[value]]
        out
    }

    result = mapply(getStats,y=y,x=x,USE.NAMES=FALSE)
    result = .finish.tests(result,df,pmethods,view=FALSE)
    each = function(...) as.vector(t(outer(c(...), c('','.lmrob','.lmRob','.rlm'), paste0)))
    result = result[.match.order(names(result), c('orindex','y','ylbl','x','xlbl','covar','bestp',
        each('n','stdbeta','p','r2','r.spartial','p.spartial','r.partial','p.partial'),
        .describe.names('x'), .describe.names('y'), each('dof'), 'bonferroni','fdr'))]
    if (view) utils::View(result)

    # todo: format as APA
    r = .test.report(result,covar)
    if (report & nrow(r)>0) {
        # p of lm, followed by those of the robust models
        ps = function(value) {
            robust = lapply(paste0(value,c('.lmrob','.lmRob','.rlm')), function(col) if (col %in% names(r)) ez.p.apa(r[[col]],prefix=0,pe=pe))
            do.call(paste, c(list(ez.p.apa(r[[value]],prefix=2,pe=pe)), .compact(robust), sep=', '))
        }
        ez.pprint(sprintf('lm(%s): n = %d, P r = %.2f, %s; SP r = %.2f, %s', r$model, r$n, r$r.partial, ps('p.partial'), r$r.spartial, ps('p.spartial')),color='cyan')
    }

    if (plot) .plot.tests(result,plotter,y,x)
    return(invisible(result))
}

#' @rdname ez.lms
#' @export
ez.regressions=ez.lms

#' glm(y~x+covar,family=binomial), for many y and/or many x
#' @param df a data frame. Internally go through dropna (no ez.2value, scale)
#' \cr glm can handel X factor by default (dummy coding), a Y factor with 2 levels is converted to 0/1 in the order of its levels
#' \cr I do not do standarization here, because
#' \cr While standardized coefficients in classic linear regression are well-defined,
#' \cr logistic regression, like other generalized linear models, present additional complexity as a result of
#' \cr the non-linear link function (logit), and non-normal error function (binomial).
#' \cr https://think-lab.github.io/d/205/
#' @param y compatible with \code{\link{ez.selcol}}, 0/1, or a factor or text with 2 levels (the odds of the second level)
#' @param x compatible with \code{\link{ez.selcol}}, can auto dummy coding factors (3 or more levels: only the second vs. the first level is returned)
#' @param covar NULL=no covar, compatible with \code{\link{ez.selcol}}
#' @param pmethods c('bonferroni','fdr'), type p.adjust.methods for all methods. This correction applies for all possible tests that have been/could be done.
#' @param error whether show error message when error occurs
#' @param ... passed to \code{\link[stats]{glm}}
#' @inheritParams ez.lms
#' @return an invisible data frame or list of data frame (if many y and many x)
#' \cr odds_ratio: odds ratio=exp(b), one unit increase in x result in the odds of being 1 for y "OR" times the odds of being 0 for y
#' \cr so that the variances of dependent and independent variables are 1.
#' \cr Therefore, standardized coefficients refer to how many standard deviations a dependent variable will change,
#' \cr per standard deviation increase in the predictor variable.
#' \cr
#' \cr dof
#' @export
ez.logistics = function(df,y,x,covar=NULL,report=TRUE,view=FALSE,plot=FALSE,pmethods=c('bonferroni','fdr'),cols=3,point.size=10,point.shape=16,lab.size=18,text.size=16,error=TRUE,pe=FALSE,...) {
    y=ez.selcol(df,y); x=ez.selcol(df,x); if (!is.null(covar)) covar=ez.selcol(df,covar)
    plotter = function(result, title) .pvalue.plot(result, function(r) log2(r$odds_ratio), "log2(Odds Ratio)", title,point.size=point.size,point.shape=point.shape,lab.size=lab.size,text.size=text.size)

    # patch to handle multiple y, multiple x
    if (length(y)>1 & length(x)>1) {
        args = .args(ez.logistics, environment(), ...)
        return(.each.test(y, function(item) .again(ez.logistics,args,y=item,plot=FALSE), plotter, plot, cols))
    }

    getStats = function(y,x){
        df = ez.dropna(df[, c(y,x,covar), drop=FALSE],print2scr=FALSE)
        if (is.factor(df[[y]]) || is.character(df[[y]])) {
            lvls = levels(factor(df[[y]]))
            if (length(lvls)==2) ez.pprint(sprintf('col %s: odds of "%s" (vs. "%s")', y, lvls[2], lvls[1]))
            df[[y]] = ez.2value(df[[y]])
        }
        if ((is.factor(df[[x]]) || is.character(df[[x]])) && length(unique(df[[x]]))>2) {
            lvls = levels(factor(df[[x]]))
            ez.pprint(sprintf('col %s has >=3 levels, only "%s" vs. "%s" is reported', x, lvls[2], lvls[1]))
        }
        form = .formula(y,x,covar)
        fields = c('p','odds_ratio','dof',.describe.names('x'),.describe.names('y'))
        .try.test(list(y=y,x=x,covar=toString(covar)), sprintf('glm(%s)',deparse1(form)), fields, error, {
            na.action=na.exclude
            sm = summary(glm(form,df,na.action=na.action,family=binomial(link="logit"),...))
            # x can be a factor. y all 0,1, but ok to have
            c(list(p=sm$coefficients[2,4], odds_ratio=exp(sm$coefficients[2,1]), dof=sm$df[2]), .describe(df[[x]],'x'), .describe(df[[y]],'y'))
        })
    }

    result = mapply(getStats,y=y,x=x,USE.NAMES=FALSE)
    result = .finish.tests(result,df,pmethods,view)

    # todo: format as APA
    r = .test.report(result,covar)
    if (report & nrow(r)>0) ez.pprint(sprintf('glm(%s): OR = %.2f, %s', r$model, r$odds_ratio, ez.p.apa(r$p,prefix=2,pe=pe)),color='cyan')

    if (plot) .plot.tests(result,plotter,y,x)
    return(invisible(result))
}

#' fisher.test(y,x), for many y and/or many x
#' @param df a data frame, internal go through dropna --> ez.2factor
#' @param y compatible with \code{\link{ez.selcol}}
#' @param pmethods c('bonferroni','fdr'), type p.adjust.methods for all methods. This correction applies for all possible tests that have been/could be done.
#' @param compare For posthoc, see more \code{\link{fisher.posthoc}}. If "row", treats the rows as the grouping variable. If "column", treats the columns as the grouping variable.
#' @param width width for toString(counts,width=width)
#' @param error whether show error message when error occurs
#' @param ... passed to \code{\link[stats]{fisher.test}} and \code{\link[stats]{chisq.test}}
#' @inheritParams ez.lms
#' @return an invisible data frame or list of data frame (if many y and many x)
#' @note odds ratio only exist for 2x2 table, otherwise NA (arbitrary assigned by jerry)
#' \cr also computes chisq.test, however whenever any of expected count in cells was less than five (not observed frequency), fisher.test preferred because of cells that have expected count less than 5.
#' \cr fisher.test() does not produce a test statistic, but SPSS does (termed as D(x), or FI(x), see p 151 of IBM SPSS Exact Tests)
#' @export
ez.fishers = function(df,y,x,report=TRUE,view=FALSE,plot=FALSE,pmethods=c('bonferroni','fdr'),compare='col',cols=3,lab.size=18,text.size=16,width=300,error=TRUE,pe=FALSE,...) {
    y=ez.selcol(df,y); x=ez.selcol(df,x)
    plotter = function(result, title) .pvalue.plot(result, function(r) if (length(y)>1 | length(x)==1) r$y else r$x, "Variable", title,lab.size=lab.size,text.size=text.size)

    # patch to handle multiple y, multiple x
    if (length(y)>1 & length(x)>1) {
        args = .args(ez.fishers, environment(), ...)
        return(.each.test(x, function(item) ez.dropna(.again(ez.fishers,args,x=item,plot=FALSE),'p',print2scr=FALSE), plotter, plot, cols))
    }

    getStats = function(y,x){
        df = ez.2factor(ez.dropna(df[, c(y,x), drop=FALSE],print2scr=FALSE))  # do ez.factorelevel also internally
        fields = c('p','p.chisq','chisq','odds_ratio','counts','total','posthoc_fisher')
        .try.test(list(y=y,x=x), sprintf('fisher.test(%s, %s)',y,x), fields, error, {
            m = fisher.test(df[[y]],df[[x]],...) # by default, pairwise NA auto removed
            # only the parameters that both tests have, eg, simulate.p.value, B
            dots = list(...); dots = dots[names(dots) %in% names(formals(chisq.test))]
            mm = suppressWarnings(do.call(chisq.test, c(list(df[[y]],df[[x]]),dots)))
            counts = table(df[[y]],df[[x]])   # by default, pairwise NA auto removed
            ph = fisher.posthoc(counts,
                compare = compare, fisher = TRUE, gtest = FALSE, chisq = TRUE,
                method = "fdr", correct = "none", cramer = FALSE, digits = 8)

            # (columns) | row1: counts | row2: counts
            by.row = function(counts, sep) paste0('(',toString(colnames(counts)),')',paste0(' | ',rownames(counts),': ',apply(counts,1,paste,collapse=sep),collapse=''))
            text = paste0('(',paste(colnames(counts),colSums(counts),sep=', ',collapse='; '),').\n',by.row(counts,'\t'),'\n',by.row(t(counts),'/'))
            list(p=m$p.value, p.chisq=mm$p.value, chisq=mm$statistic,
                # OR only exist for 2x2 table
                odds_ratio=if (is.null(m$estimate)) NA else m$estimate,
                counts=toString(text,width=width), total=sum(counts),
                posthoc_fisher=paste0('(',ph$Comparison,') ', ez.p.apa(ph$p.adj.Fisher,prefix=2,pe=pe), ', ', ez.p.apa(ph$p.adj.Chisq,prefix=0,pe=pe), collapse='; '))
        })
    }

    result = mapply(getStats,y=y,x=x,USE.NAMES=FALSE)
    result = .finish.tests(result,df,pmethods,view)

    # todo: format as APA
    r = .test.report(result)
    if (report & nrow(r)>0) {
        show = function(...) ez.pprint(sprintf(...),color='cyan')
        # sprintf('%.2e',NA) OK
        show('fisher.test(%s,%s): OR = %.2e\t%s\t\tX2 = %.2f\t%s', r$y, r$x, r$odds_ratio, ez.p.apa(r$p,prefix=2,pe=pe), r$chisq, ez.p.apa(r$p.chisq,prefix=0,pe=pe))
        show('FDR (fisher,chisq): %s', r$posthoc_fisher)
        show(' Data available for %d participants %s', r$total, r$counts)
    }

    if (plot) .plot.tests(result,plotter,y,x)
    return(invisible(result))
}

#' pairwise tests of independence for nominal data
#' @description Conducts pairwise tests for a 2-dimensional matrix,
#'              in which at at least one dimension has more than two
#'              levels, as a post-hoc test. Conducts Fisher exact, Chi-square,
#'              or G-test.
#' @param x A two-way contingency table. At least one dimension should have
#'          more than two levels.
#' @param compare If \code{"row"}, treats the rows as the grouping variable.
#'                If \code{"column"}, treats the columns as the grouping variable.
#' @param fisher  If \code{"TRUE"}, conducts fisher exact test.
#' @param gtest   If \code{"TRUE"}, conducts G-test.
#' @param chisq   If \code{"TRUE"}, conducts Chi-square test of association.
#' @param method  The method to adjust multiple p-values.
#'                See \code{stats::p.adjust}.
#' @param correct The correction method to pass to \code{DescTools::GTest}.
#' @param cramer If \code{"TRUE"}, includes and effect size, Cramer's V in the
#'               output.
#' @param digits The number of significant digits in the output.
#' @param ... Additional arguments, passed to \code{stats::fisher.test},
#'            \code{DescTools::GTest}, or \code{stats::chisq.test}.
#' @return A data frame of comparisons, p-values, and adjusted p-values.
#' @examples
#' # posthoc for fisher, essentially fisher and then apply fdr correction
#' # pairwiseNominalIndependence from rcompansion
#' # nbk %>% ez.factorelevel(c('dx','race'))->tmp
#' # table(tmp$dx,tmp$race) %>% fisher.posthoc()
#' # note: table(tmp$race,tmp$dx) %>% fisher.posthoc() is different
#' # also similar function from RVAideMemoire::fisher.multcomp
#' # but this funciton can do all (fisher, chisq and g-test)
#'
#' ### Independence test for a 4 x 2 matrix
#' data(Anderson)
#' fisher.test(Anderson)
#' Anderson = Anderson[(c("Heimlich", "Bloom", "Dougal", "Cobblestone")),]
#' PT = fisher.posthoc(Anderson,
#'                                  fisher = TRUE,
#'                                  gtest  = FALSE,
#'                                  chisq  = FALSE,
#'                                  cramer = TRUE)
#' PT
#' cldList(comparison = PT$Comparison,
#'         p.value    = PT$p.adj.Fisher,
#'         threshold  = 0.05)
#' @seealso \code{\link{pairwiseMcnemar}}, \code{\link{groupwiseCMH}},
#'           \code{\link{nominalSymmetryTest}},
#'           \code{\link{pairwiseNominalMatrix}}
#' @references \url{http://rcompanion.org/handbook/H_04.html}
#' @author Salvatore Mangiafico, \email{mangiafico@njaes.rutgers.edu}
#' @concept Chi-square G-test Fisher contingency table nominal
#' @export
fisher.posthoc = function(x, compare="row",
             fisher=TRUE, gtest=TRUE, chisq=TRUE,
             method="fdr", correct="none", cramer=FALSE, digits=3, ...)
{
    x = as.matrix(x)
    if (compare %in% c("column","col")) x = t(x)
    pairs = utils::combn(nrow(x), 2, simplify=FALSE)
    # the value of f for each pair of rows
    each = function(f) sapply(pairs, function(pair) signif(f(unname(x[pair,])), digits=digits))
    tests = list(
        Fisher = if (fisher) function(d) fisher.test(d, ...)$p.value,
        Gtest = if (gtest) function(d) DescTools::GTest(d, correct=correct, ...)$p.value,
        Chisq = if (chisq) function(d) suppressWarnings(chisq.test(d, ...))$p.value)

    Z = data.frame(Comparison=sapply(pairs, function(pair) paste(rownames(x)[pair], collapse=" : ")), stringsAsFactors=FALSE)
    for (name in names(.compact(tests))) {
        p = each(tests[[name]])
        Z[[paste0("p.",name)]] = p
        Z[[paste0("p.adj.",name)]] = signif(p.adjust(p, method=method), digits=digits)
    }
    if (cramer) Z$Cramer.V = each(DescTools::CramerV)
    return(Z)
}
