# Statistical results against calculations that do not use Rez, on random data with unequal groups and missing values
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
        expect_match(Rez:::.scatterplot.rnp(e,"y","x","lm",type,lost=4), Rez:::.p.text(r[[paste0("p.",type)]]), fixed=TRUE)
    }
    expect_match(Rez:::.scatterplot2.rnp(z,"y","x",lost=4), sub("^0","",Rez:::.p.text(r$p.spartial)), fixed=TRUE)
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
    d = random_data(6); r = quiet(ez.anovas1b(d,"y","g",p.style="raw",pe=TRUE)); p = as.numeric(regmatches(r$posthoc_tukey, gregexpr("(?<=\\) )[-.0-9e]+", r$posthoc_tukey, perl=TRUE))[[1]])
    expect_equal(p, unname(TukeyHSD(aov(y~factor(g),d))[[1]][,4]), tolerance=.02)
    expect_identical(quiet(ez.anovas1b(d,"y","g",p.style="raw")), quiet(ez.anovas1b(d,"y","g",p.style="raw")))
    # means that differ only after the second digit
    d$y = d$y/1000; m = strsplit(quiet(ez.anovas1b(d,"y","g"))$means,"\t")[[1]][c(FALSE,TRUE)]; expect_false(anyDuplicated(m)>0)
    p = quiet(ez.barplot(d,"y~g",reorder=TRUE,print2scr=FALSE)); expect_equal(levels(p$data$g), names(sort(tapply(d$y,d$g,mean,na.rm=TRUE))))
})

test_that("ez.logistics: odds ratio and p, also for a text or factor outcome", {
    for (seed in 1:4) {
        d = random_data(seed); m = summary(glm(bin~x+site,binomial,d))$coefficients["x",]; r = quiet(ez.logistics(d,"bin","x",covar="site")); expect_equal(r$p, m[[4]]); expect_equal(r$odds_ratio, exp(m[[1]]))
        d$out = ifelse(d$bin==1,"yes","no"); expect_match(printed(r2 <- ez.logistics(d,"out","x",covar="site")), 'odds of "yes"', all=FALSE); expect_equal(r2$p, r$p); expect_equal(r2$odds_ratio, r$odds_ratio)
        expect_match(printed(ez.logistics(d,"bin","site")), "only", all=FALSE)
        # numbers other than 0/1, also with a missing value or value labels
        d$num = d$bin+1; expect_match(printed(r3 <- ez.logistics(d,"num","x",covar="site")), 'odds of "2"', all=FALSE); expect_equal(r3$p, r$p); expect_equal(r3$odds_ratio, r$odds_ratio)
        d$num = haven::labelled(d$num, c(no=1,yes=2)); r3 = quiet(ez.logistics(d,"num","x",covar="site")); expect_equal(r3$p, r$p); expect_equal(r3$odds_ratio, r$odds_ratio)
        d$num = ifelse(d$bin==1,5,-9); d$num[1] = NA; r3 = quiet(ez.logistics(d,"num","x")); expect_equal(r3$p, summary(glm(bin~x,binomial,d[-1,]))$coefficients["x",4])
        d$num = factor(d$num); expect_equal(quiet(ez.logistics(d,"num","x"))$p, r3$p)
        d$num = rep_len(1:3, nrow(d)); expect_true(is.na(quiet(ez.logistics(d,"num","x"))$p))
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
    set.seed(1); a = rnorm(20,1); b = rnorm(26,0,2); s = sqrt((19*var(a)+25*var(b))/44); d = (mean(a)-mean(b))/s; es = function(...) quiet(ez.esd(...))
    expect_equal(es(m1=mean(a),s1=sd(a),n1=20,m2=mean(b),s2=sd(b),n2=26), d); expect_equal(es(t=t.test(a,b,var.equal=TRUE)$statistic[[1]],n1=20,n2=26), d)
    # paired, with different standard deviations: d_rm as in Lakens (2013), d_z * sqrt(2(1-r))
    b = .5*a+rnorm(20,0,2); r = cor(a,b); d = mean(a-b)/sd(a-b)*sqrt(2*(1-r))
    expect_equal(es(m1=mean(a),s1=sd(a),m2=mean(b),s2=sd(b),r=r), d); expect_equal(es(m12=mean(a-b),s12=sd(a-b),r=r), d); expect_equal(es(t=t.test(a,b,paired=TRUE)$statistic[[1]],n=20,r=r), d)
    # what the help says: r from the standard deviations, and r=0 with means and standard deviations
    expect_equal((var(a)+var(b)-var(a-b))/(2*sd(a)*sd(b)), r); expect_equal(es(m1=mean(a),s1=sd(a),m2=mean(b),s2=sd(b),r=0), mean(a-b)/sqrt((var(a)+var(b))/2))
    # equal standard deviations: the same d as for independent groups
    z = as.vector(scale(a)); y = as.vector(scale(b))-.7; expect_equal(es(m1=mean(z),s1=1,m2=mean(y),s2=1,r=cor(z,y)), es(m1=mean(z),s1=1,n1=20,m2=mean(y),s2=1,n2=20))
    expect_equal(round(c(es(t=2.5,n1=20,n2=20), es(m1=10,s1=2,n1=20,m2=8,s2=2.5,n2=22), es(t=2.5,n=20,r=.5), es(m12=1.5,s12=3,r=.5), es(m1=10,s1=2,m2=8,s2=2.5,r=.5)),2), c(.79,.88,.56,.5,.87))
    expect_error(ez.esd(t=2,n=20), "from t, n. Give one"); expect_error(ez.esd(), "from nothing"); expect_error(ez.esd(t=2,n1=20,n2=20,r=.5), "cannot calculate"); expect_error(ez.esd(t=2,n=20,r=5), "from -1 to 1")
})

test_that("ez.2na: text, numbers, own codes, and whole data frames", {
    d = data.frame(id=1:4, score=c(5,999,Inf,NaN), town=c(" x","","NA","y"), f=factor(c("a","-99","b","N/A")), day=as.Date("2026-01-01")+c(0:2,NA), code=c("999","a","b","c"))
    out = printed(r <- ez.2na(d)); expect_equal(r$score, c(5,999,NA,NA)); expect_equal(r$town, c("x",NA,NA,"y")); expect_equal(as.character(r$f), c("a","-99","b",NA)); expect_equal(r[c("id","day","code")], d[c("id","day","code")]); expect_false(anyNA(d$town))
    expect_match(out, "2 values to NA in column score", all=FALSE); expect_match(out, "1 values to NA in column f", all=FALSE); expect_length(out, 3)
    out = printed(r <- ez.2na(d,"score",na.values=999)); expect_equal(r$score, c(5,NA,NA,NA)); expect_equal(r[-2], d[-2]); expect_match(out, "3 values", all=FALSE)
    r = ez.2na(d,na.values=c(-99,999),print2scr=FALSE); expect_equal(levels(r$f), c("a","b")); expect_equal(r$code, c(NA,"a","b","c")); expect_equal(printed(r2 <- ez.2na(r)), character()); expect_equal(r2, r)
    expect_type(ez.2na(1:3), "integer"); expect_equal(ez.2na(c(TRUE,NA)), c(TRUE,NA)); expect_equal(ez.2na(matrix(c("a","","b","."),2),print2scr=FALSE), matrix(c("a",NA,"b",NA),2)); expect_equal(ez.2na(matrix(c(0,Inf),1),print2scr=FALSE), matrix(c(0,NA),1))
    x = ez.labelvar(ez.labelval(c(1,2,9), c(no=1,yes=2,refused=9)), "Answer"); r = ez.2na(x,na.values=9,print2scr=FALSE); expect_equal(unname(ez.labelval(r)), c("no","yes")); expect_equal(ez.labelvar(r), "Answer"); expect_equal(as.vector(r), c(1,2,NA))
})

test_that("random numbers of the user go on after a test", {
    d = random_data(1); set.seed(5); expected = rnorm(4); set.seed(5); got = rnorm(1)
    quiet(ez.lms(d,"y","x")); got = c(got,rnorm(1)); quiet(ez.anovas1b(d,"y","g")); got = c(got,rnorm(1)); quiet(ez.logistics(d,"bin","x")); expect_equal(c(got,rnorm(1)), expected)
})

test_that("correlations: values, p, stars, factors with numbers", {
    d = random_data(8)[c("x","y","age")]; r = ez.r(d,print2scr=FALSE); expect_equal(r[1,2], cor(d$x,d$y,use="complete.obs")); expect_equal(ez.r(d,cor.method="spearman",print2scr=FALSE)["x","age"], cor(d$x,d$age,use="complete.obs",method="spearman"))
    m = ez.corrmatrix(d,path=NULL); p = cor.test(d$x,d$y)$p.value; expect_equal(gsub("[^*]","",m["y","x"]), if (p<.001) "***" else if (p<.01) "**" else if (p<.05) "*" else "")
    f = data.frame(a=factor(c(10,9,8,7,2)),b=c("10","9","8","7","2"),n=c(10,9,8,7,2)); expect_equal(unname(ez.r(f)), matrix(1,3,3))
    c1 = on_device(ez.corrmap(d,order="hclust")); q = cor.test(d$x,d$age)$p.value; expect_equal(dimnames(c1$r), dimnames(c1$p)); expect_equal(c1$p["x","age"], q); expect_equal(is.na(c1$r["x","age"]), q>.05); expect_equal(c1$r["x","y"], if (p>.05) NA_real_ else cor(d$x,d$y,use="complete.obs"))
})

test_that("ez.boxcox: p of strong transformations, and force=FALSE transforms only skewed data", {
    set.seed(3); skewed = exp(rnorm(200,2,1)); normal = rnorm(200,50,3)
    expect_false(any(grepl("= NA",printed(ez.boxcox(skewed,plot=FALSE)),fixed=TRUE)))
    out = printed(r <- ez.boxcox(skewed,force=FALSE,plot=FALSE)); expect_equal(as.vector(r), log(skewed)); expect_match(printed(r <- ez.boxcox(normal,force=FALSE,plot=FALSE)), "No transformation", all=FALSE); expect_equal(r, normal)
})

test_that("ez.boxcox with zeros or negative values: Yeo-Johnson by its formula, and normal data need no transformation", {
    yj = function(y, l) ifelse(y>=0, if (abs(l)<1e-9) log(pmax(y,0)+1) else ((pmax(y,0)+1)^l-1)/l, if (abs(l-2)<1e-9) -log(1-pmin(y,0)) else -((1-pmin(y,0))^(2-l)-1)/(2-l))
    loglik = function(l, y) {z = yj(y,l); -length(y)/2*log(mean((z-mean(z))^2))+(l-1)*sum(sign(y)*log(abs(y)+1))}
    set.seed(5); for (y in list(c(0,0,0,rexp(60)), rt(60,4)*3+1, rexp(60)*5-1, rpois(60,2), rnorm(60))) {
        b = Rez:::.boxcox(y); best = optimize(loglik, c(-10,10), y=y, maximum=TRUE, tol=1e-8); p = function(l) pchisq(2*(best$objective-loglik(l,y)),1,lower.tail=FALSE)
        expect_equal(b$lambda.raw, best$maximum, tolerance=1e-3); expect_equal(b$p.lambda, p(b$lambda), tolerance=1e-3); expect_equal(b$needed, p(1)<.05); expect_equal(as.vector(b$power(b$lambda)), yj(y,b$lambda))
    }
    expect_equal(as.vector(b$power(1)), y)
    # it was 96% with bcnPower
    expect_lt(mean(replicate(100, Rez:::.boxcox(rnorm(50))$needed)), .15)
    y = c(-2,0,3,NA,50,1,2,8); expect_match(printed(r <- ez.boxcox(y,plot=FALSE,method="modified.tukey")), "Yeo-Johnson transformations", all=FALSE); expect_equal(order(r), order(y)); expect_equal(is.na(r), is.na(y), ignore_attr=TRUE)
})

test_that("ez.2long and ez.2wide put each value where it belongs", {
    set.seed(6); n = 12; w = data.frame(id=sample(100,n), g=sample(letters,n), HAM_Pre=rnorm(n), BDI_Pre=rnorm(n), HAM_Post=rnorm(n), BDI_Post=rnorm(n), BDI_total=1:n)
    same = function(r) for (m in c("BDI","HAM")) for (t in c("Pre","Post")) expect_equal(r[[m]][r$session==t][match(w$id,r$id[r$session==t])], w[[paste0(m,"_",t)]])
    # reshape of base R swaps the measures if their names are not in alphabetical order and the columns are in one vector
    for (m in list(c("HAM","BDI"), c("BDI","HAM"), list(HAM=c("HAM_Pre","HAM_Post"),BDI="BDI_Pre, BDI_Post"))) {r = ez.2long(w,"id","session",m,c("Pre","Post"),print2scr=FALSE); same(r); expect_equal(names(r), c("id","g","BDI_total","session",if (is.list(m)) names(m) else m)); expect_equal(levels(r$session), c("Pre","Post"))}
    b = stats::reshape(w,idvar="id",timevar="session",times=c("Pre","Post"),v.names=c("BDI","HAM"),varying=list(c("BDI_Pre","BDI_Post"),c("HAM_Pre","HAM_Post")),direction="long"); r = ez.2long(w,"id","session",c("BDI","HAM"),c("Pre","Post"),print2scr=FALSE); r$session = as.character(r$session); expect_equal(r, b, ignore_attr=TRUE)
    # and back, also from rows in any order
    r = r[sample(nrow(r)),]; b = ez.2wide(r,"id","session",c("BDI","HAM")); b = b[match(w$id,b$id),]; expect_equal(b[names(w)], w, ignore_attr=TRUE)
    expect_equal(ez.2wide(r,"id","session",c("BDI","HAM")), stats::reshape(r,idvar="id",timevar="session",v.names=c("BDI","HAM"),direction="wide",sep="_"), ignore_attr=TRUE)
})

test_that("ez.2long and ez.2wide: names, gaps and mistakes", {
    q = function(...) ez.2long(..., print2scr=FALSE)
    # numbers, 01, no sep, a measure that starts like another, a measure without one of the repetitions, names with spaces
    expect_equal(q(data.frame(id=1:2,t_1=5:6,t_10=7:8),"id","time","t")$time, c(1,1,10,10)); expect_equal(levels(q(data.frame(id=1,t_01=5,t_02=7),"id","time","t")$time), c("01","02")); expect_equal(q(data.frame(id=1,q1=5,q2=7),"id","item","q",sep="")$q, c(5,7))
    r = q(data.frame(id=1,B_a=1,B_b=2,B_sum_a=3,B_sum_b=4),"id","t",c("B","B_sum")); expect_equal(r$B, 1:2); expect_equal(r$B_sum, 3:4)
    out = printed(r <- ez.2long(data.frame(id=1:2,`my x`=3:4,B_a=1:2,B_b=2:3,H_b=c("u","v"),check.names=FALSE),"id","t",c("B","H"))); expect_equal(r$H, c(NA,NA,"u","v")); expect_equal(names(r), c("id","my x","t","B","H")); expect_equal(out, c("B = B_a, B_b","H = NA, H_b"))
    # factors with other levels, dates
    r = q(data.frame(id=1:2,f_1=factor(c("a","b")),f_2=factor(c("c","a")),d_1=as.Date("2026-01-01")+0:1,d_2=as.Date("2027-01-01")+0:1),"id","t",c("f","d")); expect_equal(as.character(r$f), c("a","b","c","a")); expect_equal(r$d, as.Date(c("2026-01-01","2026-01-02","2027-01-01","2027-01-02")))
    d = data.frame(id=1:2, B_a=1:2, B_b=3:4)
    expect_error(q(d,"id","t","X"), "no column X_"); expect_error(q(d,"id","t","B",c("a","z")), "no measure has a column for z"); expect_error(q(d,"id","t",list("B_a")), "name the measures"); expect_error(q(d,"id","t",list(B=c("B_a","B_b")),1:3), "2 columns for 3 repetitions")
    expect_error(q(rbind(d,d),"id","t","B"), "must be different in each row"); expect_error(q(cbind(d,B=1),"id","t","B"), "already a column B"); expect_error(q(data.frame(id=1,B_a=1,B_b="x"),"id","t","B"), "different types")
    l = data.frame(id=c(1,1,2), k=c("x","x","y"), t=c("a","b","a"), B=1:3, age=c(30,31,40)); w = function(...) ez.2wide(...)
    expect_warning(r <- w(l,"id","t","B"), "age differs within id"); expect_equal(r, data.frame(id=1:2,k=c("x","y"),age=c(30,40),B_a=c(1L,3L),B_b=c(2L,NA))); expect_no_warning(w(l,c("id","k"),"t","B",drop="age")); expect_equal(names(w(l,c("id","k"),"t")), c("id","k","B_a","age_a","B_b","age_b"))
    expect_error(w(rbind(l,l[1,]),"id","t","B",drop="age"), "more than one row for id=1, t=a"); expect_error(w(replace(l,"t",c("a",NA,"b")),"id","t","B"), "missing values"); expect_error(w(cbind(l,B_a=1),"id","t","B",drop="age"), "already a column B_a")
    expect_equal(names(w(data.frame(id=1,t=factor(c("Post","Pre"),c("Pre","Post","Never")),B=1:2),"id","t")), c("id","B_Pre","B_Post"))
})

test_that("mistakes stop instead of changing data without a message", {
    f = factor(c("low","mid","high","low",NA)); expect_error(ez.factorder(f,c("low","mdi","high")), "not in the data: mdi. Without a place in the order: mid"); expect_error(ez.factorder(f,"AZ"), "unknown order"); expect_error(ez.factorder(data.frame(f),"f","nocol:za"), "unknown order")
    # levels without data are allowed, and so is leaving out one
    expect_equal(levels(ez.factorder(f,c("none","low","mid","high"))), c("none","low","mid","high")); expect_equal(as.character(ez.factorder(f,c("low","high"))), c("low",NA,"high","low",NA)); expect_equal(levels(ez.factorder(factor(c("a","a")),"a")), "a"); expect_equal(levels(ez.factorder(factor(1:3),3:1)), c("3","2","1"))
    expect_error(ez.arrayfun(function(a,b) a+b, matrix(1:6,2), matrix(1:2,1)), "same size: 2x3, 1x2"); expect_error(ez.arrayfun(function(a) c(a,a), 1:3), "one value"); expect_equal(ez.arrayfun(toupper,c("a","b")), c("A","B"), ignore_attr=TRUE)
    expect_equal(ez.colvalues(c("0.5","00.5","007a","000",NA,"010")), c("0.5","0.5","7A","0",NA,"10"))
})

test_that("ez.vc writes code that gives the same values", {
    for (x in list(c("it's","a\"b","back\\slash","two\nlines",NA,"\u00e9"), c(TRUE,NA,FALSE), c(1.5,NA,-2), 1:3)) expect_equal(ez.eval(ez.vc(x)), x)
    expect_equal(as.character(ez.vv(c("it's",NA))), "'it\\'s', NA"); expect_equal(ez.eval(ez.vc(factor(c("b","a")))), c("b","a")); expect_null(ez.eval(ez.vc(character(0)))); expect_equal(as.character(ez.vv(1:2,quote=TRUE)), "'1', '2'")
})

test_that("only one log is on", {
    f = c(tempfile(),tempfile()); on.exit(unlink(f)); n = sink.number()
    out = printed({before = sink.number(); ez.logon(f[1]); cat("one\n"); ez.logon(f[2]); cat("two\n"); ez.logoff(); after = sink.number(); cat("three\n"); ez.logoff()})
    expect_equal(after, before); expect_equal(sink.number(), n); expect_match(out, "no log is on", all=FALSE)
    expect_equal(grep("^(one|two|three)",readLines(f[1]),value=TRUE), "one"); expect_equal(grep("^(one|two|three)",readLines(f[2]),value=TRUE), "two"); expect_match(readLines(f[1]), "log off", all=FALSE)
    # a log that was already ended with sink()
    printed({ez.logon(f[1]); sink(); ez.logoff()}); expect_equal(sink.number(), n)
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
    for (p in list(ez.barplot(d,"y~g",print2scr=FALSE), ez.lineplot(d,"y~g"))) {expect_equal(p$data$avgAverage, as.vector(tapply(d$y,d$g,mean,na.rm=TRUE))); expect_equal(p$data$se, as.vector(tapply(d$y,d$g,se)))}
    # four variables: every combination is drawn on its own
    for (f in list(ez.barplot,ez.lineplot)) {e = ggplot2::layer_data(f(cars2(),"mpg~cyl|am,vs"),1); expect_false(any(is.na(e$fill)&is.na(e$colour))); expect_gt(length(unique(paste(e$fill,e$colour))), 3)}
    # ancova with numbers as groups has adjusted means of the groups, not a regression line
    d$num = as.numeric(d$g); a = suppressMessages(ez.barplot(d,"y~num+age",print2scr=FALSE)); b = suppressMessages(ez.barplot(d,"y~g+age",print2scr=FALSE)); expect_equal(a$data$avgAverage, b$data$avgAverage); expect_equal(a$data$se, b$data$se)
    n = Rez:::.count.pct(cars2(),c("cyl","am"),"cyl"); t = prop.table(table(mtcars$cyl,mtcars$am),1); expect_equal(n$pct, as.vector(t(t))[as.vector(t(t))>0])
})

test_that("codes and labels stay together", {
    for (x in list(c("3","10","3"), factor(c("10","9","8"),c("9","10","8")), c("b","a","c"), factor(c("lo","hi"),c("lo","hi")), factor(c(1,5,9)))) {
        v = ez.2value(x); l = attr(v,"labels"); expect_equal(names(l)[match(as.vector(v),l)], as.character(x)); expect_equal(as.character(ez.2label(v)), as.character(x))
    }
    expect_equal(as.vector(ez.2value(c("3","10"),start.at=0)), c(0,7)); d = data.frame(a=factor(c("x","y","x"))); expect_equal(as.character(ez.recode(d,"a","'x'='y';'y'='x'")$a), c("y","x","y"))
    expect_equal(ez.duplicated(c("a","b","c","b","d","a"),vecgroup=TRUE), c(1,2,0,2,0,1)); d = data.frame(f=factor(c("lo","hi",NA),c("lo","hi"))); expect_equal(levels(quiet(ez.dropna(d))$f), c("lo","hi"))
})

test_that("ages, dates and small helpers", {
    dob = as.Date(c("2000-03-01","1999-12-31","1980-02-29","1990-06-15")); end = as.Date("2020-03-01")
    expect_equal(floor(ez.age(dob,end)), c(20,20,40,29)); expect_equal(ez.age(dob[1],end), 20); expect_equal(ez.age(dob,end,units="days"), as.numeric(end-dob)); expect_length(na.omit(ez.age(dob)), 4)
    days = seq(as.Date("2010-01-31"),as.Date("2012-03-05"),1); expect_true(all(diff(ez.age(rep(days[1],length(days)),days))>-1e-9)); expect_true(all(ez.age(rep(days[1],length(days)),days,units="months")>=0))
    expect_equal(ez.strrev(c("abc","de",NA)), c("cba","ed",NA)); expect_equal(ez.num(c(".5","-.25","1")), c(.5,-.25,1)); expect_equal(ez.colvalues(c("0","007","00")), c("0","7","0"), ignore_attr=TRUE)
    expect_equal(ez.date(1.7e12,"JavaScript"), as.Date("2023-11-14")); expect_equal(ez.date(43831), as.Date("2020-01-01")); expect_equal(ez.date(737791,"Matlab"), as.Date("2020-01-01")); expect_null(attributes(ez.coalesce(c(NA,"a"))))
    expect_equal(unname(ez.p(c(.05,.01,.001,.0001),"star")), c("ns","*","**","***"))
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

test_that("ez.lms by a numeric column has all groups, and names that are no R names work", {
    r = ez.lms(mtcars,"mpg~wt|am",report=FALSE); expect_setequal(names(r), c("ALL","0","1")); p = function(d) summary(lm(mpg~wt,d))$coefficients[2,4]
    expect_equal(r[["0"]]$p, p(mtcars[mtcars$am==0,])); expect_equal(r[["1"]]$p, p(mtcars[mtcars$am==1,])); expect_equal(r$ALL$p, p(mtcars))
    # disp-hp was calculated as disp minus hp
    d = mtcars; d[["disp-hp"]] = mtcars$wt; d[["2nd"]] = mtcars$qsec; d[["c-1"]] = factor(mtcars$cyl)
    m = summary(lm(mpg~wt+qsec,mtcars))$coefficients
    expect_equal(ez.lms(d,"mpg","disp-hp",covar="2nd",report=FALSE)$p, m[2,4]); expect_equal(ez.lms(d,"disp-hp","mpg",report=FALSE)$p, p(mtcars))
    expect_equal(ez.lms(d,"mpg","2nd",model="lmrob",report=FALSE)$p.lmrob, ez.lms(mtcars,"mpg","qsec",model="lmrob",report=FALSE)$p.lmrob)
    expect_equal(ez.logistics(d,"am","disp-hp",report=FALSE)$p, summary(glm(am~wt,binomial,mtcars))$coefficients[2,4]); expect_equal(ez.zresidize(d,"mpg","disp-hp",scale=FALSE)$mpg, unname(resid(lm(mpg~wt,mtcars))))
    # multcomp and effects cannot use such a name: NA and a message, never the result of c minus 1
    expect_match(printed(r <- ez.anovas1b(d,"mpg","c-1",report=FALSE)), "NA returned", all=FALSE); expect_true(is.na(r$p))
})

test_that("small results: ez.dprime, ez.corrmatrix, ez.count, ez.outlier", {
    one = ez.dprime(10,2,0,8,adjusted=FALSE); expect_equal(one, ez.dprime(c(10,10),c(2,2),c(0,0),c(8,8),adjusted=FALSE)[1,], ignore_attr=TRUE); expect_true(is.na(one$dprime))
    expect_equal(trimws(ez.corrmatrix(data.frame(a=c(1,2,3,4,5),b=1,c=c(2,1,4,3,9)),path=NULL)["b","a"]), "NA"); expect_equal(names(ez.count(data.frame("a b"=c(1,NA),check.names=FALSE),dim=2)), "a b")
})

test_that("numbers stored as a factor or text keep their values", {
    likert = c(1,2,5,4,3,3,2,5,4,4,1,3); d = data.frame(y=likert, x=seq_along(likert)*c(1,3), g=factor(rep(c("a","b"),6)))
    for (as in list(factor, as.character)) {
        f = d; f$y = as(d$y)
        expect_equal(ez.corrmatrix(f,path=NULL), ez.corrmatrix(d,path=NULL)); expect_match(ez.corrmatrix(f,path=NULL)["y","Mean (SD)"], sprintf("%.2f",mean(likert)), fixed=TRUE)
        for (col in c("means","raw.adj.mean.sd","p")) expect_equal(ez.anovas1b(f,"y","g",report=FALSE)[[col]], ez.anovas1b(d,"y","g",report=FALSE)[[col]])
        printed(r <- ez.lms(f,"x","y",report=FALSE)); m = ez.lms(d,"x","y",report=FALSE); expect_equal(r$p, m$p); expect_equal(r$stdbeta, m$stdbeta)
    }
    # words still count from 0, eg, the share of yes
    expect_match(ez.corrmatrix(data.frame(a=likert,b=rep(c("no","yes"),6)),path=NULL)["b","Mean (SD)"], "0.50", fixed=TRUE)
})

test_that("formulas in place of other packages: G-test, correlations of two sets, robust F test, colors of matlab", {
    # the G-test is the likelihood ratio test of a loglinear model without interaction
    t = matrix(c(12,5,3,9,7,14),2); d = as.data.frame(as.table(t)); m = suppressWarnings(glm(Freq~Var1+Var2,poisson,d)); expect_equal(Rez:::.gtest.p(t), pchisq(deviance(m),2,lower.tail=FALSE))
    # Sokal & Rohlf: q of Williams for 2 x 2, and half a count closer to the expected ones
    t = matrix(c(12,5,3,9),2); G = qchisq(Rez:::.gtest.p(t),1,lower.tail=FALSE); n = sum(t); q = 1+(n*sum(1/rowSums(t))-1)*(n*sum(1/colSums(t))-1)/(6*n)
    expect_equal(qchisq(Rez:::.gtest.p(t,"williams"),1,lower.tail=FALSE), G/q); expect_equal(Rez:::.gtest.p(t,"yates"), Rez:::.gtest.p(t+matrix(c(-.5,.5,.5,-.5),2)))
    expect_error(Rez:::.gtest.p(matrix(1:6,2),"yates"), "two rows"); expect_error(fisher.posthoc(t,correct=1), '"williams"')
    d = airquality; for (cm in c("pearson","spearman")) {
        r = on_device(suppressWarnings(ez.corrmap(d,c("Ozone","Wind"),c("Solar.R","Temp"),cor.method=cm,sig.level=1)))
        one = if (cm=="pearson") cor.test(d$Ozone,d$Solar.R) else {ok = complete.cases(d$Ozone,d$Solar.R); cor.test(rank(d$Ozone[ok]),rank(d$Solar.R[ok]))}
        expect_equal(c(r$r["Ozone","Solar.R"],r$p["Ozone","Solar.R"]), c(one$estimate[[1]],one$p.value))
    }
    z = as.data.frame(scale(mtcars[c("mpg","wt")])); m = suppressWarnings(MASS::rlm(mpg~wt,z,maxit=500)); s = summary(m, method="XtWX")$coefficients["wt","t value"]
    expect_equal(quiet(ez.lms(mtcars,"mpg","wt",model="rlm",report=FALSE))$p, pf(s^2,1,30,lower.tail=FALSE))
    # from colorRamps 2.3.4
    expect_equal(ez.palette("matlab1",nn=5), c("#0000FF", "#0080FF", "#FFFFFF", "#FF8000", "#FF0000")); expect_equal(ez.palette("matlab2",nn=5), c("#0000FF", "#00FFFF", "#80FF80", "#FFFF00", "#FF0000"))
    expect_equal(ez.transpose(data.frame(n=c("x","y"),a=1:2),make.names="n",keep.names="k"), data.frame(k="a",x=1L,y=2L))
})
