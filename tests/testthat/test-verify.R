# Statistical results against calculations that do not use ezR, on random data with unequal groups and missing values
quiet = function(code) {capture.output(r <- suppressMessages(code)); r}
random_data = function(seed) {
    set.seed(seed); n = 70
    d = data.frame(g=sample(c("a","b","c"),n,TRUE,c(.5,.3,.2)), site=sample(c("s1","s2","s3","s4"),n,TRUE), sex=factor(sample(c("m","f"),n,TRUE)), age=rnorm(n,40,9), x=rnorm(n))
    d$y = .4*d$x + .03*d$age + (d$g=="b")*.8 + as.numeric(factor(d$site))%%2 + rnorm(n); d$bin = as.numeric(d$y+rnorm(n)>median(d$y))
    for (v in c("x","y","age")) d[sample(n,3),v] = NA
    d
}
partial_r = function(d, y, x, covar, both=TRUE) {
    d = na.omit(d[c(y,x,covar)]); f = function(v) resid(lm(reformulate(covar,v), d)); r = cor(if (both) f(y) else d[[y]], f(x))
    dof = nrow(d) - ncol(model.matrix(reformulate(c(x,covar)),d)); list(r=r, p=2*pt(-abs(r)*sqrt(dof/(1-r^2)), dof))
}

test_that("ez.lms: regression, partial and semipartial correlation with numeric, two-level and nominal covariates", {
    for (seed in 1:6) for (covar in list("age", "sex", "site", c("age","site","sex"))) {
        d = random_data(seed); r = quiet(ez.lms(d,"y","x",covar=covar,model="lm"))
        used = na.omit(d[c("y","x",covar)]); m = summary(lm(reformulate(c("x",covar),"y"), used)); b = m$coefficients["x",]
        expect_equal(r$p, b[[4]]); expect_equal(r$n, nrow(used)); expect_equal(r$dof, m$df[2]); expect_equal(r$r2, m$r.squared); expect_equal(r$stdbeta, b[[1]]*sd(used$x)/sd(used$y))
        p = partial_r(d,"y","x",covar); s = partial_r(d,"y","x",covar,FALSE)
        expect_equal(r$r.partial, p$r); expect_equal(r$p.partial, p$p); expect_equal(r$p.partial, r$p); expect_equal(r$r.spartial, s$r); expect_equal(r$p.spartial, s$p)
    }
    r = quiet(ez.lms(random_data(1),"y","x",model="lm")); ct = with(random_data(1), cor.test(x,y)); expect_equal(r$r.partial, ct$estimate[[1]]); expect_equal(r$p.partial, ct$p.value)
    # robust models are close to lm for normal data, and by= is the same as a subset
    r = quiet(ez.lms(random_data(2),"y","x",covar="age")); expect_equal(c(r$stdbeta.lmrob,r$stdbeta.lmRob,r$stdbeta.rlm), rep(r$stdbeta,3), tolerance=.3)
    d = random_data(3); d$g = factor(d$g); r = quiet(ez.lms(d,"y~x+age|g",model="lm")); expect_equal(r$b$p, quiet(ez.lms(d[d$g=="b",],"y","x",covar="age",model="lm"))$p); expect_equal(r$ALL$n, sum(complete.cases(d[c("x","y","age")])))
})

test_that("the p value in a scatter plot counts the covariates", {
    d = random_data(4); r = quiet(ez.lms(d,"y","x",covar=c("age","site"),model="lm")); z = quiet(ez.zresidize(ez.dropna(d,c("x","y","age","site")),"x",c("age","site")))
    for (type in c("spartial","partial")) {
        e = if (type=="partial") quiet(ez.zresidize(z,"y",c("age","site"))) else z
        expect_match(ezR:::.scatterplot.rnp(e,"y","x","lm",type,lost=4), ezR:::.p.text(r[[paste0("p.",type)]]), fixed=TRUE)
    }
    expect_match(ezR:::.scatterplot2.rnp(z,"y","x",lost=4), sub("^0","",ezR:::.p.text(r$p.spartial)), fixed=TRUE)
    expect_match(ez.scatterplot(d,"y~x+age+site",print2scr=FALSE)$gghistory, "lost = 4", fixed=TRUE); expect_match(ez.scatterplot2(d,"y~x+age+site")$gghistory, "lost = 4", fixed=TRUE)
    expect_no_error(drawn(ez.scatterplot(d,"y~x+age||g",print2scr=FALSE))); p = ez.scatterplot(d,"y~x+age|||g",print2scr=FALSE); expect_no_error(drawn(p))
    e = na.omit(d[c("y","x","age","g")]); e = e[e$g=="b",]; expect_equal(sort(p$panel.args[[2]]$x), sort(as.vector(resid(lm(x~age,e)))), tolerance=1e-8)
})

test_that("ez.anovas1b: F, p, eta squared, means and Tukey", {
    for (seed in 1:5) for (covar in list(NULL, "age", c("age","site"))) {
        d = random_data(seed); r = quiet(ez.anovas1b(d,"y","g",covar=covar)); used = na.omit(d[c("y","g",covar)]); used$g = factor(used$g)
        m = lm(reformulate(c("g",covar),"y"), used); m0 = lm(reformulate(c("1",covar),"y"), used); a = anova(m0,m)
        expect_equal(r$p, a[2,6]); expect_equal(r$F, a[2,5]); expect_equal(r$petasq2, a[2,4]/(a[2,4]+a[2,2])); expect_equal(r$MSE, summary(m)$sigma^2); expect_equal(r$total, nrow(used)); expect_equal(r$dof, paste(a[2,3],a[2,1],sep=", "))
        if (is.null(covar)) avg = tapply(used$y,used$g,mean) else {
            # at the mean of the covariates
            mm = model.matrix(m); avg = sapply(levels(used$g), function(l) {at = colMeans(mm); at[c("gb","gc")] = c(l=="b",l=="c"); sum(at*coef(m))})
        }
        expect_equal(strsplit(r$means,"\t")[[1]], c(rbind(levels(used$g), sprintf("%.2f",avg))))
    }
    d = random_data(6); r = quiet(ez.anovas1b(d,"y","g",prefix=9,pe=TRUE)); p = as.numeric(regmatches(r$posthoc_tukey, gregexpr("(?<=\\) )[-.0-9e]+", r$posthoc_tukey, perl=TRUE))[[1]])
    expect_equal(p, unname(TukeyHSD(aov(y~factor(g),d))[[1]][,4]), tolerance=.02)
    expect_identical(quiet(ez.anovas1b(d,"y","g",prefix=9)), quiet(ez.anovas1b(d,"y","g",prefix=9)))
    # means that differ only after the second digit
    d$y = d$y/1000; m = strsplit(quiet(ez.anovas1b(d,"y","g"))$means,"\t")[[1]][c(FALSE,TRUE)]; expect_false(anyDuplicated(m)>0)
    p = quiet(ez.barplot(d,"y|g",reorder=TRUE,print2scr=FALSE)); expect_equal(levels(p$data$g), names(sort(tapply(d$y,d$g,mean,na.rm=TRUE))))
})

test_that("ez.logistics: odds ratio and p, also for a text or factor outcome", {
    for (seed in 1:4) {
        d = random_data(seed); m = summary(glm(bin~x+site,binomial,d))$coefficients["x",]; r = quiet(ez.logistics(d,"bin","x",covar="site")); expect_equal(r$p, m[[4]]); expect_equal(r$odds_ratio, exp(m[[1]]))
        d$out = ifelse(d$bin==1,"yes","no"); expect_match(printed(r2 <- ez.logistics(d,"out","x",covar="site")), 'odds of "yes"', all=FALSE); expect_equal(r2$p, r$p); expect_equal(r2$odds_ratio, r$odds_ratio)
        expect_match(printed(ez.logistics(d,"bin","site")), "only", all=FALSE)
    }
})

test_that("ez.fishers and fisher.posthoc: every pair, corrected p", {
    d = random_data(7); r = quiet(ez.fishers(d,"sex","g")); t = table(d$sex,d$g); expect_equal(r$p, fisher.test(t)$p.value); expect_equal(r$p.chisq, chisq.test(t)$p.value); expect_equal(r$total, sum(t))
    h = fisher.posthoc(t,compare="col",cramer=TRUE,digits=9); p = c(fisher.test(t[,1:2])$p.value, fisher.test(t[,c(1,3)])$p.value, fisher.test(t[,2:3])$p.value)
    expect_equal(h$p.Fisher, p, tolerance=1e-6); expect_equal(h$p.adj.Fisher, p.adjust(p,"fdr"), tolerance=1e-6); expect_equal(h$Comparison, c("a : b","a : c","b : c"))
    expect_equal(h$Cramer.V[1], sqrt(chisq.test(t[,1:2],correct=FALSE)$statistic[[1]]/sum(t[,1:2])), tolerance=1e-6)
    r = quiet(ez.fishers(d,"sex","g",workspace=3e5)); expect_equal(r$p.chisq, chisq.test(t)$p.value)
    r = quiet(ez.fishers(d,"sex",c("g","site"),pmethods=c("bonferroni","fdr"))); expect_equal(r$bonferroni, p.adjust(r$p,"bonferroni")); expect_equal(r$fdr, p.adjust(r$p,"fdr"))
})

test_that("signal detection: Hautus (1995) correction, no sensitivity at chance", {
    r = ez.dprime(c(9,10,5,20),c(2,10,50,0),c(1,10,5,0),c(7,10,50,20)); h = (c(9,10,5,20)+.5)/(c(10,20,10,20)+1); f = (c(2,10,50,0)+.5)/(c(9,20,100,20)+1)
    expect_equal(r$dprime, qnorm(h)-qnorm(f)); expect_equal(r$c, -(qnorm(h)+qnorm(f))/2); expect_equal(r$beta, dnorm(qnorm(h))/dnorm(qnorm(f))); expect_equal(r$dprime[2:3], c(0,0)); expect_equal(r$c[2:3], c(0,0))
    r = ez.dprime(8,2,2,8,adjusted=FALSE); expect_equal(r$dprime, qnorm(.8)-qnorm(.2)); expect_equal(r$aprime, .5+(.6*1.6)/(4*.8*.8)); expect_equal(r$correct, .8)
})

test_that("effect sizes follow from t tests of raw data", {
    set.seed(1); a = rnorm(20,1); b = rnorm(26); s = sqrt((19*var(a)+25*var(b))/44); d = (mean(a)-mean(b))/s
    expect_equal(quiet(ez.es.t.independent.msn(mean(a),sd(a),20,mean(b),sd(b),26)), d); expect_equal(quiet(ez.es.t.independent.tn(t.test(a,b,var.equal=TRUE)$statistic[[1]],20,26)), d)
    b = .5*a+rnorm(20); r = cor(a,b); e = quiet(ez.es.t.paired.msr(mean(a),sd(a),mean(b),sd(b),r)); expect_equal(quiet(ez.es.t.paired.m12s12r(mean(a-b),sd(a-b),r)), e); expect_equal(quiet(ez.es.t.paired.tnr(t.test(a,b,paired=TRUE)$statistic[[1]],20,r)), e)
})

test_that("random numbers of the user go on after a test", {
    d = random_data(1); set.seed(5); expected = rnorm(4); set.seed(5); got = rnorm(1)
    quiet(ez.lms(d,"y","x")); got = c(got,rnorm(1)); quiet(ez.anovas1b(d,"y","g")); got = c(got,rnorm(1)); quiet(ez.logistics(d,"bin","x")); expect_equal(c(got,rnorm(1)), expected)
})

test_that("correlations: values, p, stars, factors with numbers", {
    d = random_data(8)[c("x","y","age")]; r = ez.r(d,print2scr=FALSE); expect_equal(r[1,2], cor(d$x,d$y,use="complete.obs")); expect_equal(ez.r(d,cor.method="spearman",print2scr=FALSE)["x","age"], cor(d$x,d$age,use="complete.obs",method="spearman"))
    m = ez.corrmatrix(d,file=NULL); p = cor.test(d$x,d$y)$p.value; expect_equal(gsub("[^*]","",m["y","x"]), if (p<.001) "***" else if (p<.01) "**" else if (p<.05) "*" else "")
    f = data.frame(a=factor(c(10,9,8,7,2)),b=c("10","9","8","7","2"),n=c(10,9,8,7,2)); expect_equal(unname(ez.r(f)), matrix(1,3,3))
    c1 = on_device(ez.corrmap(d,order="hclust")); q = cor.test(d$x,d$age)$p.value; expect_equal(dimnames(c1$r), dimnames(c1$p)); expect_equal(c1$p["x","age"], q); expect_equal(is.na(c1$r["x","age"]), q>.05); expect_equal(c1$r["x","y"], if (p>.05) NA_real_ else cor(d$x,d$y,use="complete.obs"))
})

test_that("ez.boxcox tells when the rounded lambda of car fits badly", {
    # rounded to 1 although -1 is estimated
    y = {set.seed(42); sample(4,60,TRUE); sample(4,60,TRUE); round(rnorm(60),2)}; y[3] = 9; y[7] = NA; expect_match(printed(ez.boxcox(y,plot=FALSE)), "fits badly", all=FALSE)
    expect_false(any(grepl("fits badly", printed(ez.boxcox(mtcars$mpg,plot=FALSE)))))
})

test_that("ez.boxcox: p of strong transformations, and force=FALSE transforms only skewed data", {
    set.seed(3); skewed = exp(rnorm(200,2,1)); normal = rnorm(200,50,3)
    expect_false(any(grepl("NA, gamma",printed(ez.boxcox(skewed,plot=FALSE)),fixed=TRUE)))
    out = printed(r <- ez.boxcox(skewed,force=FALSE,plot=FALSE)); expect_equal(as.vector(r), log(skewed)); expect_match(printed(r <- ez.boxcox(normal,force=FALSE,plot=FALSE)), "No transformation", all=FALSE); expect_equal(r, normal)
})

test_that("ez.outlier removes only outliers from a data frame", {
    d = data.frame(x=c(1:20,200,NA),i=1:22); expect_equal(quiet(ez.outlier(d,"x"))$i, c(1:20,22)); expect_match(printed(ez.outlier(c(rep(1,9),2),method="mad")), "MAD is 0", all=FALSE)
})

test_that("ez.maxnp keeps the most complete variables first", {
    set.seed(9); d = data.frame(full=1:60, a=rnorm(60), b=rnorm(60), c=rnorm(60)); miss = sample(60,30); d$a[miss] = NA; d$b[miss[1:28]] = NA; d$c[sample(60,3)] = NA
    r = on_device(ez.maxnp(d)); expect_equal(r$orderedVar[1:2], c("full","c")); expect_equal(on_device(ez.maxnp(airquality))$sampleNum[5:6], c(146,111)); expect_equal(r$sampleNum, sapply(1:4, function(i) sum(complete.cases(d[r$orderedVar[1:i]])))); expect_no_error(on_device(ez.maxnp(d["full"])))
})

test_that("means and standard errors in plots", {
    d = random_data(10); d$g = factor(d$g); se = function(v) sd(v,na.rm=TRUE)/sqrt(sum(!is.na(v)))
    for (p in list(ez.barplot(d,"y|g",print2scr=FALSE), ez.lineplot(d,"y|g"))) {expect_equal(p$data$avgAverage, as.vector(tapply(d$y,d$g,mean,na.rm=TRUE))); expect_equal(p$data$se, as.vector(tapply(d$y,d$g,se)))}
    # four variables: every combination is drawn on its own
    for (f in list(ez.barplot,ez.lineplot)) {e = ggplot2::layer_data(f(cars2(),"mpg~cyl am vs"),1); expect_false(any(is.na(e$fill)&is.na(e$colour))); expect_gt(length(unique(paste(e$fill,e$colour))), 3)}
    # ancova with numbers as groups has adjusted means of the groups, not a regression line
    d$num = as.numeric(d$g); a = suppressMessages(ez.barplot(d,"y|num+age",print2scr=FALSE)); b = suppressMessages(ez.barplot(d,"y|g+age",print2scr=FALSE)); expect_equal(a$data$avgAverage, b$data$avgAverage); expect_equal(a$data$se, b$data$se)
    n = ezR:::.count.pct(cars2(),c("cyl","am"),"cyl"); t = prop.table(table(mtcars$cyl,mtcars$am),1); expect_equal(n$pct, as.vector(t(t))[as.vector(t(t))>0])
})

test_that("codes and labels stay together", {
    for (x in list(c("3","10","3"), factor(c("10","9","8"),c("9","10","8")), c("b","a","c"), factor(c("lo","hi"),c("lo","hi")), factor(c(1,5,9)))) {
        v = ez.2value(x); l = attr(v,"labels"); expect_equal(names(l)[match(as.vector(v),l)], as.character(x)); expect_equal(as.character(ez.2label(v)), as.character(x))
    }
    expect_equal(as.vector(ez.2value(c("3","10"))), c(0,7)); d = data.frame(a=factor(c("x","y","x"))); expect_equal(as.character(ez.recode(d,"a","'x'='y';'y'='x'")$a), c("y","x","y"))
    expect_equal(ez.duplicated(c("a","b","c","b","d","a"),vecgroup=TRUE), c(1,2,0,2,0,1)); d = data.frame(f=factor(c("lo","hi",NA),c("lo","hi"))); expect_equal(levels(quiet(ez.dropna(d))$f), c("lo","hi"))
})

test_that("ages, dates and small helpers", {
    dob = as.Date(c("2000-03-01","1999-12-31","1980-02-29","1990-06-15")); end = as.Date("2020-03-01")
    expect_equal(floor(ez.age(dob,end)), c(20,20,40,29)); expect_equal(ez.age(dob[1],end), 20); expect_equal(ez.age(dob,end,units="days"), as.numeric(end-dob)); expect_length(na.omit(ez.age(dob)), 4)
    days = seq(as.Date("2010-01-31"),as.Date("2012-03-05"),1); expect_true(all(diff(ez.age(rep(days[1],length(days)),days))>-1e-9)); expect_true(all(ez.age(rep(days[1],length(days)),days,units="months")>=0))
    expect_equal(ez.strrev(c("abc","de",NA)), c("cba","ed",NA)); expect_equal(ez.num(c(".5","-.25","1")), c(.5,-.25,1)); expect_equal(ez.clcoldata(c("0","007","00")), c("0","7","0"), ignore_attr=TRUE)
    expect_equal(ez.date(1.7e12,"JavaScript"), as.Date("2023-11-14")); expect_equal(ez.date(43831), as.Date("2020-01-01")); expect_equal(ez.date(737791,"Matlab"), as.Date("2020-01-01")); expect_null(attributes(ez.coalesce(c(NA,"a"))))
    expect_equal(unname(ez.p.apa(c(.05,.01,.001,.0001),prefix=-1)), c("ns","*","**","***"))
})

test_that("ez.recode equals base R", {
    set.seed(5); n = 200
    d = data.frame(x=round(rnorm(n),1), s=sample(c("a","b","c",NA),n,TRUE), f=factor(sample(c("lo","mid","hi",NA),n,TRUE), c("lo","mid","hi","none"))); d$x[1:9] = NA
    x = d$x; s = d$s; f = as.character(d$f); new = function(col, rules) ez.recode(d,col,rules)[[col]]
    expect_equal(new("x","lo:-0.5=1; -0.4:0.5=2; 0.6:hi=3"), as.numeric(cut(x, c(-Inf,-0.45,0.55,Inf))))
    # the last rule counts, else comes last wherever it stands and includes missing values
    expect_equal(new("x","-1:0=1; 0:1=2"), ifelse(is.na(x), NA, ifelse(x>=0 & x<=1, 2, ifelse(x>=-1 & x<0, 1, x))))
    expect_equal(new("x","else=9; 0:hi=1"), ifelse(!is.na(x) & x>=0, 1, 9)); expect_equal(new("x","NA=NA; 0:hi=1; else=0"), as.numeric(x>=0))
    expect_equal(new("x","0:hi-1=0"), ifelse(!is.na(x) & x>=0 & x<=max(x,na.rm=TRUE)-1, 0, x)); expect_equal(new("x","0:hi='up'; else='down'"), ifelse(x %in% x[x>=0 & !is.na(x)], "up", "down"))
    expect_equal(new("s","'a'='b'; 'b'='a'"), unname(c(a="b",b="a",c="c")[s])); expect_equal(new("s","c('a','c')=1"), ifelse(s %in% c("a","c"), "1", s))
    expect_identical(new("f","'lo':'mid'='low'"), factor(ifelse(f %in% c("lo","mid"), "low", f), c("hi","none","low"))); expect_identical(new("f","NA='?'; 'hi'='lo'"), factor(ifelse(is.na(f), "?", ifelse(f=="hi","lo",f)), c("lo","mid","none","?")))
    # was missing: a logical new value of a factor
    expect_equal(as.character(new("f","'lo'=TRUE; else=FALSE")), ifelse(f %in% "lo", "TRUE", "FALSE"))
})
