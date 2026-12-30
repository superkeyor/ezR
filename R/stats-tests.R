# anova, regression, logistic regression, Fisher test for many y and x

# y ~ x + a + b from names
.formula = function(y, ...) {
    # only names that need it get backticks: "a-b" would be a minus b
    name = function(v) vapply(v, function(one) if (one=='') '' else deparse1(as.name(one), backtick=TRUE), '')
    as.formula(paste0(name(y), " ~ ", paste(name(c(...)), collapse = " + ")), env=parent.frame())
}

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
.finish.tests = function(stats, df, pmethods) {
    result = data.frame(t(stats))
    result[] = lapply(result,unlist)
    # p.adjust corrects only for the tests with a non-NA p
    for (method in pmethods) result[[method]] = stats::p.adjust(result[['p']],method=method)
    labels = ez.labelvar(df); ylbl = labels[result$y]; xlbl = labels[result$x]
    result$ylbl = rep(if (is.null(ylbl)) '' else ylbl, length.out=nrow(result))
    result$xlbl = rep(if (is.null(xlbl)) '' else xlbl, length.out=nrow(result))
    result$orindex = seq_len(nrow(result))
    ez.colorder(result,'orindex first; ylbl after y; xlbl after x') %>% dplyr::arrange(p)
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

# the variables of a test: columns as in ez.colsel, or without x everything in y, eg, "y~x+a+b" (forms: see .cmd)
.test.vars = function(df, y, x, covar=NULL, by=NULL, forms) {
    if (is.null(x) || grepl('~',y[1],fixed=TRUE)) {
        cmd = .cmd(y, forms)
        y = cmd$y; x = cmd$x
        if (!is.null(cmd$covar)) covar = cmd$covar
        if (!is.null(cmd$z)) by = cmd$z
    }
    lapply(list(y=y, x=x, covar=covar, by=by), function(col) if (!is.null(col)) ez.colsel(df,col))
}

# what all functions for many y and/or many x do around their test. Returns a data frame with a row for each test,
# or for several y and several x a list of them, one for each y or x
# fun, args: the function itself and its arguments (.args), with y, x, covar from .test.vars
# split: 'y' or 'x', what the list is for. each: changes a result of this list
# test: function(y, x) for one test, see .try.test. arrange: puts the columns in order
# show: prints the results that worked, see .test.report
# effect, xlab: the x axis of the plot, see .pvalue.plot
.run.tests = function(fun, args, split, test, show, effect, xlab, arrange=identity, each=identity) {
    y = args$y; x = args$x
    look = args[intersect(names(args), c('point.size','point.shape','lab.size','text.size'))]
    plotter = function(result, title) do.call(.pvalue.plot, c(list(result, effect, xlab, title), look))
    if (length(y)>1 && length(x)>1) {
        run = function(item) each(do.call(.again, c(list(fun, args), stats::setNames(list(item),split), plot=FALSE)))
        return(.each.test(args[[split]], run, plotter, args$plot, args$cols))
    }

    result = arrange(.finish.tests(mapply(test,y=y,x=x,USE.NAMES=FALSE), args$df, args$pmethods))
    if (args$view) utils::View(result)
    r = .test.report(result,args$covar)
    if (args$report && nrow(r)>0) show(r)
    if (args$plot) {
        pp = plotter(result, if (length(x)==1) x else y)
        if (!is.null(pp)) print(pp)
    }
    invisible(result)
}

#' one-way anova or ancova with posthoc tests, y~x+covar, for many y and/or many x
#' @details For one between-subject factor x ("1b"). Rows with missing values are left out for each test, y becomes a number (\code{\link{ez.2value}}) and x a factor.
#' A covariate that is a factor or text is dummy coded. Uses \code{\link[stats]{aov}} with type III sums of squares (\code{\link[car]{Anova}}),
#' and Tukey posthoc tests.
#' \cr
#' \cr Repeated measures, mixed models and interactions are not possible here: see \code{\link[stats]{aov}}, \code{\link[nlme]{lme}}
#' @param df a data frame
#' @param y the outcome columns, evaluated by \code{\link{ez.colsel}}, or everything in one text: "y~x", "y~x+covar1+covar2", for one y and one x, see \link{ez.cmd}
#' @param covar covariates, evaluated by \code{\link{ez.colsel}}. NULL=none
#' @param reportF include F in the printed list of means
#' @param pmethods methods to correct p for the number of tests in this call, see \code{\link{p.adjust.methods}}. Each one gives a column
#' @param p.style how p is written, see \code{\link{ez.p}}
#' @param ... passed to \code{\link[stats]{aov}}
#' @inheritParams ez.lms
#' @return a data frame with a row for each test, sorted by p, invisibly. A list of data frames if there are several y and several x
#' \cr petasq2: (partial) eta squared
#' \cr dof: degrees of freedom of F
#' \cr means, raw.adj.mean.sd: mean and SD of each group, adjusted for the covariates if there are any. In Excel, Data > Text to Columns splits them into columns
#' \cr posthoc_tukey: p of each pair of groups
#' @note Eta squared is the share of the total variance of y that x explains: SSx/SStotal. In a one-way anova it is the same as partial eta squared and as R2 of lm. Like R2, it is biased and gets larger with each variable that is added.
#' \cr
#' \cr Partial eta squared is the share that x explains of what the other variables do not explain: SSx/(SSx+SSerror).
#' \cr
#' \cr posthoc results are very close to spss output, but may have tiny differences (e.g., R .304 vs. SPSS .310)
#' @examples
#' r = ez.anovas1b(iris, "Sepal.Length~Species")
#' r = ez.anovas1b(iris, "Sepal.Length~Species+Petal.Width")       # ancova
#' r = ez.anovas1b(iris, c("Sepal.Length","Sepal.Width"), "Species")
#' r[c("y","x","p","petasq2","bonferroni")]
#' @seealso \code{\link{ez.lms}} for a numeric x, \code{\link{ez.fishers}} for a categorical y, \code{\link{ez.barplot}}
#' @export
ez.anovas1b = function(df,y,x=NULL,covar=NULL,report=TRUE,reportF=FALSE,view=FALSE,plot=FALSE,cols=3,pmethods=c('bonferroni','fdr'),point.size=10,point.shape=16,lab.size=18,text.size=16,error=TRUE,p.style='p',pe=FALSE,...) {
    .choice(p.style, c('value','sign','p','star','raw'))
    v = .test.vars(df, y, x, covar, forms=c("y~x","y~x+a+b"))
    y = v$y; x = v$x; covar = v$covar
    args = .args(ez.anovas1b, environment(), ...)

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
                posthoc_tukey=paste0('(',names(ph$test$tstat),') ', ez.p(ph$test$pvalues,p.style=p.style,pe=pe),'; ',collapse=''),
                uniques_drop_na.x=length(unique(original[[x]])),
                nlevels.x=nlevels(original[[x]])),
                .describe(original[[y]],'y'))
        })
    }

    report.anova = function(r) {
        show = function(...) ez.pprint(sprintf(...),color='cyan')
        p0 = ez.p(r$p,p.style='value',pe=pe)
        show(paste0('levels: %s\n','aov(%s): %s\t%s'), r$lvls, r$model, r$raw.adj.mean.sd, if (reportF) sprintf('%.2f\t%s',r$F,p0) else p0)
        show('Tukey: %s', r$posthoc_tukey)
        show(' Data available for %d participants (%s).', r$total, r$counts)
        # https://stackoverflow.com/a/13353595/2292993
        show('aov(%s): F(%s) = %.2f, MSE = %.2f, %s, %s = %s', r$model, r$dof, r$F, r$MSE, ez.p(r$p,p.style=p.style,pe=pe),
            if (is.null(covar)) 'etasq2' else 'partial etasq2', sub('^0','',sprintf("%.2f", r$petasq2)))
    }

    .run.tests(ez.anovas1b, args, 'x', getStats, report.anova, function(r) r$petasq2, expression(eta[p]^2),
        arrange=function(result) ez.colorder(result,'raw.adj.mean.sd, posthoc_tukey last'))
}

#' linear regression with standardized coefficients, y~x+covar, for many y and/or many x
#' @details Rows with missing values are left out for each test, then all variables become numbers (\code{\link{ez.2value}}) and z scores, so that the slope is a
#' standardized beta, an effect size that can be compared between variables. Scaling does not change p.
#' \cr
#' \cr A factor x with 2 levels, such as sex, gives the same p as in lm(). With 3 or more levels it is used as a number, with a message:
#' use \code{\link{ez.anovas1b}} instead. As a covariate it is dummy coded.
#' @param df a data frame
#' @param y the outcome columns, evaluated by \code{\link{ez.colsel}}, or everything in one text: "y~x", "y~x+covar1+covar2", "y~x+covar|by", for one y and one x, see \link{ez.cmd}
#' @param x the predictor columns, evaluated by \code{\link{ez.colsel}}. Each one is tested in its own model
#' @param covar covariates that are in every model, evaluated by \code{\link{ez.colsel}}. NULL=none. A factor or text with 3 or more levels is dummy coded
#' @param by name of a grouping column: the tests are done with all rows (ALL), and for each group. The result is then a list. NULL=no groups
#' @param report print the results (in APA format)
#' @param model one or more of 'lm' (the usual one, always included), and the robust 'lmrob' (MM-type Estimators, robustbase), 'lmRob' (chooses the algorithm itself, robust), 'rlm' (MASS). By default all four
#' @param view open the result in the data viewer
#' @param plot plot -log10(p) of each test against its effect size. The black line is p = 0.05 after Bonferroni correction (for the tests that have a p), the grey line is p = 0.05
#' @param pmethods methods to correct p for the number of tests in this call that have a p, see \code{\link{p.adjust.methods}}. Each one gives a column
#' @param cols number of columns of the figure if there are several plots. NULL=automatic
#' @param point.size size of the points
#' @param point.shape shape of the points, see \code{\link[graphics]{pch}}
#' @param lab.size font size of the axis titles
#' @param text.size font size of the axis texts
#' @param error whether to show a message if a test fails. Its row in the result is NA in any case
#' @param pe print the exact p in scientific notation when it is very small, eg, 3.14e-04 instead of < .001
#' @param ... passed to the function of the model. With several models, an argument may not be OK for all of them
#' @return a data frame with a row for each test, sorted by p, invisibly. A list of data frames if there are several y and several x
#' \cr All values are for x, not for the covariates. The columns of lm have no ending, those of the other models end with .lmrob, .lmRob, .rlm:
#' \cr n: number of rows used. dof: degrees of freedom of the residuals
#' \cr stdbeta: change of y in standard deviations if x increases by one standard deviation. Without covariates it equals the correlation r
#' \cr p: p value of x in the model
#' \cr r2: explained variance of the whole model
#' \cr r.spartial, p.spartial: semi-partial correlation, covariates are removed from x only. The same as ppcor::spcor.test
#' \cr r.partial, p.partial: partial correlation, covariates are removed from x and y. The same as ppcor::pcor.test and Partial Correlations in SPSS
#' \cr bonferroni, fdr: p of lm, corrected
#' \cr bestp: the model with the smallest p
#' @note p and p.partial are the same. Without covariates, the partial and semi-partial r both are the plain correlation r.
#' \cr
#' \cr The semi-partial correlation is never larger than the partial one (absolute values). Partial correlation is the same for (y,x) and (x,y), semi-partial is not.
#' \cr
#' \cr If you remove the covariates by hand (\code{\link{ez.zresidize}}) and correlate the residuals, r is the same, but p is a bit too small, because
#' the test does not know about the covariates. Here they are counted in the degrees of freedom (n - 2 - number of covariate parameters).
#' \cr
#' \cr r2.rlm, r.spartial.rlm and r.partial.rlm are NA, but their p values are available, because I do not know how to get them from rlm yet
#' @examples
#' r = ez.lms(mtcars, "mpg~wt", model="lm")
#' r = ez.lms(mtcars, "mpg~wt+hp", model="lm")                  # hp is a covariate
#' r = ez.lms(mtcars, "mpg", c("wt","hp","qsec"), model="lm")   # three tests
#' r[c("y","x","stdbeta","p","fdr")]
#' r = ez.lms(mtcars, "mpg~wt|am", model="lm")                  # all, am=0, am=1
#' names(r)
#'
#' \dontrun{
#' # the same as in the package ppcor
#' r = ez.lms(iris, "Sepal.Length~Sepal.Width+Petal.Width", model="lm")
#' ppcor::pcor.test(iris$Sepal.Length, iris$Sepal.Width, iris$Petal.Width)
#' ppcor::spcor.test(iris$Sepal.Length, iris$Sepal.Width, iris$Petal.Width)
#' }
#'
#' # how a factor with 2 levels is coded changes the intercept, but not the slope of x or its p
#' y = c(1,2,3,4,5,6); x = c(2,4,15,20,25,36)
#' z = factor(c('m','m','m','f','f','f'))
#' summary(lm(y~x+z))
#' summary(lm(y~x+ez.2value(z,start.at=2)))
#' # with 3 levels, codes as numbers are another model than dummy coding
#' f = factor(c('m','m','u','u','f','f'))
#' summary(lm(y~x+f))
#' summary(lm(y~x+ez.2value(f)))
#' @seealso \code{\link{ez.anovas1b}} for groups, \code{\link{ez.logistics}} for a y with two values, \code{\link{ez.scatterplot}}
#' @export
ez.lms = function(df,y,x=NULL,covar=NULL,by=NULL,report=TRUE,model=c('lm', 'lmrob', 'lmRob', 'rlm'),view=FALSE,plot=FALSE,pmethods=c('bonferroni','fdr'),cols=3,point.size=10,point.shape=16,lab.size=18,text.size=16,error=TRUE,pe=FALSE,...) {
    v = .test.vars(df, y, x, covar, by, .cmd.regression(3))    # | || ||| differ only in the plots
    y = v$y; x = v$x; covar = v$covar; by = v$by
    args = .args(ez.lms, environment(), ...)

    # another patch to handle by groups
    if (!is.null(by)){
        # for all and for groups, assuming no factor level named ALL
        # rbind() would make numbers NA, because the group ALL is a factor
        if (is.numeric(df[[by]])) df[[by]] = ez.2factor(df[[by]])
        tmp = df; tmp[[by]] = factor('ALL'); df = base::rbind(tmp,df)
        groups = ez.factordrop(df[[by]])
        ez.print( sprintf('%s ...', toString(levels(groups))) )
        return(invisible(lapply(base::split(df,groups,drop=TRUE), function(group) .again(ez.lms,args,df=group,by=NULL))))
    }

    model = unique(c('lm',model)) # always include lm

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
                # robust F test (Wald) of the predictor
                robust = summary(m, method="XtWX")
                p = pf(coef(m)[[2]]^2/(robust$cov.unscaled[2,2]*robust$stddev^2), 1, robust$df[2], lower.tail=FALSE)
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

    each = function(...) as.vector(t(outer(c(...), c('','.lmrob','.lmRob','.rlm'), paste0)))
    arrange = function(result) result[.match.order(names(result), c('orindex','y','ylbl','x','xlbl','covar','bestp',
        each('n','stdbeta','p','r2','r.spartial','p.spartial','r.partial','p.partial'),
        .describe.names('x'), .describe.names('y'), each('dof'), 'bonferroni','fdr'))]

    # todo: format as APA
    report.lm = function(r) {
        # p of lm, followed by those of the robust models
        ps = function(value) {
            robust = lapply(paste0(value,c('.lmrob','.lmRob','.rlm')), function(col) if (col %in% names(r)) ez.p(r[[col]],p.style='value',pe=pe))
            do.call(paste, c(list(ez.p(r[[value]],p.style='p',pe=pe)), .compact(robust), sep=', '))
        }
        ez.pprint(sprintf('lm(%s): n = %d, P r = %.2f, %s; SP r = %.2f, %s', r$model, r$n, r$r.partial, ps('p.partial'), r$r.spartial, ps('p.spartial')),color='cyan')
    }

    .run.tests(ez.lms, args, 'y', getStats, report.lm, function(r) r$stdbeta, "Standardized Coefficient", arrange=arrange)
}

#' logistic regression with odds ratios, y~x+covar, for many y and/or many x
#' @details Rows with missing values are left out for each test. Unlike in \code{\link{ez.lms}}, the variables are not standardized,
#' because standardized coefficients are not well-defined for logistic regression, see https://think-lab.github.io/d/205/
#' @param df a data frame
#' @param y the outcome columns, evaluated by \code{\link{ez.colsel}}: 0/1, or a factor, text or other numbers
#' with 2 values, eg, 1/2 (the odds of the second one).
#' Or everything in one text: "y~x", "y~x+covar1+covar2", see \link{ez.cmd}
#' @param x the predictor columns, evaluated by \code{\link{ez.colsel}}. Each one is tested in its own model.
#' A factor is dummy coded. With 3 or more levels, only the second vs. the first level is returned
#' @param covar covariates that are in every model, evaluated by \code{\link{ez.colsel}}. NULL=none
#' @param pmethods methods to correct p for the number of tests in this call, see \code{\link{p.adjust.methods}}. Each one gives a column
#' @param ... passed to \code{\link[stats]{glm}}
#' @inheritParams ez.lms
#' @return a data frame with a row for each test, sorted by p, invisibly. A list of data frames if there are several y and several x
#' \cr odds_ratio: exp(b), the odds of y=1 are multiplied by this number if x increases by one unit. 1=no effect
#' \cr dof: degrees of freedom of the residuals
#' @examples
#' r = ez.logistics(mtcars, "am~wt+hp")                      # hp is a covariate
#' r = ez.logistics(mtcars, "am", "wt", covar="hp")           # the same
#' r = ez.logistics(mtcars, "am", c("wt","hp","qsec"))
#' @seealso \code{\link{ez.lms}} for a numeric y, \code{\link{ez.fishers}}
#' @export
ez.logistics = function(df,y,x=NULL,covar=NULL,report=TRUE,view=FALSE,plot=FALSE,pmethods=c('bonferroni','fdr'),cols=3,point.size=10,point.shape=16,lab.size=18,text.size=16,error=TRUE,pe=FALSE,...) {
    v = .test.vars(df, y, x, covar, forms=c("y~x","y~x+a+b"))
    y = v$y; x = v$x; covar = v$covar
    args = .args(ez.logistics, environment(), ...)

    getStats = function(y,x){
        df = ez.dropna(df[, c(y,x,covar), drop=FALSE],print2scr=FALSE)
        # numbers such as 1/2, which glm refuses
        if (is.numeric(df[[y]]) && length(unique(df[[y]]))==2 && any(df[[y]]<0 | df[[y]]>1)) df[[y]] = factor(df[[y]])
        if (is.factor(df[[y]]) || is.character(df[[y]])) {
            lvls = levels(factor(df[[y]]))
            if (length(lvls)==2) ez.pprint(sprintf('col %s: odds of "%s" (vs. "%s")', y, lvls[2], lvls[1]))
            # 0/1 also for levels like 1/3, whose distance ez.2value would keep
            df[[y]] = if (length(lvls)==2) as.numeric(df[[y]]==lvls[2]) else ez.2value(df[[y]])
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

    # todo: format as APA
    report.glm = function(r) ez.pprint(sprintf('glm(%s): OR = %.2f, %s', r$model, r$odds_ratio, ez.p(r$p,p.style='p',pe=pe)),color='cyan')

    .run.tests(ez.logistics, args, 'y', getStats, report.glm, function(r) log2(r$odds_ratio), "log2(Odds Ratio)")
}

#' Fisher's exact test and chi-square test of two categorical variables, for many y and/or many x
#' @details Rows with missing values are left out for each test, and both variables become factors.
#' \cr p is from Fisher's test, p.chisq from the chi-square test. Fisher is preferred if any expected (not observed) count is less than 5.
#' @param df a data frame
#' @param y the columns for the rows of the table, evaluated by \code{\link{ez.colsel}}. Or both variables in one text: "y~x", see \link{ez.cmd}
#' @param x the columns for the columns of the table, evaluated by \code{\link{ez.colsel}}
#' @param pmethods methods to correct p for the number of tests in this call, see \code{\link{p.adjust.methods}}. Each one gives a column
#' @param compare which groups the posthoc tests compare: "col" (default)=the levels of x, "row"=the levels of y, see \code{\link{fisher.posthoc}}
#' @param width maximum length of the text with the counts
#' @param ... passed to \code{\link[stats]{fisher.test}} and \code{\link[stats]{chisq.test}}
#' @inheritParams ez.lms
#' @return a data frame with a row for each test, sorted by p, invisibly. A list of data frames if there are several y and several x
#' \cr odds_ratio: only for a 2x2 table, otherwise NA
#' \cr posthoc_fisher: p of each pair of groups, corrected by fdr, from Fisher's test and from the chi-square test
#' @note fisher.test() does not produce a test statistic, but SPSS does (termed as D(x), or FI(x), see p 151 of IBM SPSS Exact Tests)
#' @examples
#' r = ez.fishers(MASS::survey, "Smoke~Sex")                   # posthoc: female vs. male
#' r = ez.fishers(MASS::survey, "Smoke~Sex", compare="row")    # posthoc: pairs of smoking groups
#' r = ez.fishers(mtcars, c("cyl","gear"), "am")
#' @seealso \code{\link{ez.table}}, \code{\link{ez.countplot}}
#' @export
ez.fishers = function(df,y,x=NULL,report=TRUE,view=FALSE,plot=FALSE,pmethods=c('bonferroni','fdr'),compare='col',cols=3,lab.size=18,text.size=16,width=300,error=TRUE,pe=FALSE,...) {
    v = .test.vars(df, y, x, forms="y~x")
    y = v$y; x = v$x
    args = .args(ez.fishers, environment(), ...)

    getStats = function(y,x){
        df = ez.2factor(ez.dropna(df[, c(y,x), drop=FALSE],print2scr=FALSE))  # do ez.factordrop also internally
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
                posthoc_fisher=paste0('(',ph$Comparison,') ', ez.p(ph$p.adj.Fisher,p.style='p',pe=pe), ', ', ez.p(ph$p.adj.Chisq,p.style='value',pe=pe), collapse='; '))
        })
    }

    # todo: format as APA
    report.fisher = function(r) {
        show = function(...) ez.pprint(sprintf(...),color='cyan')
        # sprintf('%.2e',NA) OK
        show('fisher.test(%s,%s): OR = %.2e\t%s\t\tX2 = %.2f\t%s', r$y, r$x, r$odds_ratio, ez.p(r$p,p.style='p',pe=pe), r$chisq, ez.p(r$p.chisq,p.style='value',pe=pe))
        show('FDR (fisher,chisq): %s', r$posthoc_fisher)
        show(' Data available for %d participants %s', r$total, r$counts)
    }

    .run.tests(ez.fishers, args, 'x', getStats, report.fisher, function(r) if (length(y)>1 | length(x)==1) r$y else r$x, "Variable",
        each=function(result) ez.dropna(result,'p',print2scr=FALSE))
}

# p of the G-test (likelihood ratio) of independence for a table of counts
.gtest.p = function(d, correct='none') {
    n = sum(d); expected = outer(rowSums(d), colSums(d))/n; df = prod(dim(d)-1)
    if (correct=='yates') {
        if (any(dim(d)!=2)) stop("Yates' correction needs two rows and two columns")
        # each count half a count closer to the expected one
        d = d - .5*sign(det(d))*matrix(c(1,-1,-1,1),2)
    }
    G = 2*sum(ifelse(d==0, 0, d*log(d/expected)))
    if (correct=='williams') G = G/(1 + (n*sum(1/rowSums(d))-1)*(n*sum(1/colSums(d))-1)/(6*n*df))
    pchisq(G, df, lower.tail=FALSE)
}

#' posthoc tests for a table of counts: compare each pair of rows or columns
#' @description Fisher's exact test, G-test and chi-square test for each pair, with corrected p values, for a table in which
#' at least one variable has more than two levels.
#' @param x a two-way table of counts, eg, from table()
#' @param compare "row" compares the rows with each other, "col" or "column" the columns
#' @param fisher whether to do Fisher's exact test
#' @param gtest whether to do the G-test
#' @param chisq whether to do the chi-square test
#' @param method how p is corrected for the number of pairs, see \code{\link{p.adjust.methods}}
#' @param correct correction for the G-test: "none", "williams", or "yates" (only for two rows and two columns)
#' @param cramer whether to add the effect size Cramer's V
#' @param digits number of significant digits in the result
#' @param ... passed to both \code{\link[stats]{fisher.test}} and \code{\link[stats]{chisq.test}}
#' @return a data frame with a row for each pair: p, and p.adj, the corrected p, of each test
#' @examples
#' counts = table(MASS::survey$Exer, MASS::survey$Smoke)
#' fisher.test(counts)
#' fisher.posthoc(counts)                                                    # pairs of exercise groups
#' fisher.posthoc(counts, compare="column", gtest=FALSE, cramer=TRUE)        # pairs of smoking groups
#' @seealso \code{\link{ez.fishers}}, which does this by itself
#' @references \url{https://rcompanion.org/handbook/H_04.html}
#' @author Salvatore Mangiafico, \email{mangiafico@@njaes.rutgers.edu} (pairwiseNominalIndependence in the package rcompanion)
#' @concept Chi-square G-test Fisher contingency table nominal
#' @export
fisher.posthoc = function(x, compare="row",
             fisher=TRUE, gtest=TRUE, chisq=TRUE,
             method="fdr", correct="none", cramer=FALSE, digits=3, ...)
{
    .choice(correct, c('none','williams','yates'))
    x = as.matrix(x)
    if (compare %in% c("column","col")) x = t(x)
    pairs = utils::combn(nrow(x), 2, simplify=FALSE)
    # the value of f for each pair of rows
    each = function(f) sapply(pairs, function(pair) signif(f(unname(x[pair,])), digits=digits))
    tests = list(
        Fisher = if (fisher) function(d) fisher.test(d, ...)$p.value,
        Gtest = if (gtest) function(d) .gtest.p(d, correct),
        Chisq = if (chisq) function(d) suppressWarnings(chisq.test(d, ...))$p.value)

    Z = data.frame(Comparison=sapply(pairs, function(pair) paste(rownames(x)[pair], collapse=" : ")), stringsAsFactors=FALSE)
    for (name in names(.compact(tests))) {
        p = each(tests[[name]])
        Z[[paste0("p.",name)]] = p
        Z[[paste0("p.adj.",name)]] = signif(p.adjust(p, method=method), digits=digits)
    }
    if (cramer) Z$Cramer.V = each(function(d) sqrt(suppressWarnings(chisq.test(d, correct=FALSE)$statistic)[[1]] / (sum(d)*(min(dim(d))-1))))
    return(Z)
}
