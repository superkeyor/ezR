# The analyses against direct calls of R's own functions, so that these tests know the right answer
# instead of an earlier result of ezR.

quiet = function(expr) {on_device(utils::capture.output(r <- suppressMessages(suppressWarnings(expr)))); r}
same = function(got, want) testthat::expect_equal(unname(got), unname(want), tolerance=1e-6)

test_that("ez.anovas1b is a one-way anova", {
    r = quiet(ez.anovas1b(cars2(), "mpg~cyl")); a = summary(aov(mpg~cyl, cars2()))[[1]]
    same(r$F, a[1,"F value"]); same(r$p, a[1,"Pr(>F)"]); same(r$MSE, a[2,"Mean Sq"])
    same(r$petasq2, a[1,"Sum Sq"]/sum(a[,"Sum Sq"])); expect_equal(r$dof, "2, 29")
})

test_that("ez.anovas1b with a covariate is an ancova", {
    r = quiet(ez.anovas1b(cars2(), "mpg~cyl+wt"))
    full = lm(mpg~wt+cyl, mtcars |> transform(cyl=factor(cyl))); a = anova(update(full, .~.-cyl), full)
    same(r$F, a$F[2]); same(r$p, a[["Pr(>F)"]][2]); same(r$MSE, summary(full)$sigma^2)
    same(r$petasq2, a[["Sum of Sq"]][2]/a$RSS[1])
})

test_that("ez.lms is a linear regression", {
    r = quiet(ez.lms(mtcars, "mpg~wt+hp", model="lm", report=FALSE)); m = summary(lm(mpg~wt+hp, mtcars))
    same(r$p, coef(m)["wt",4]); same(r$r2, m$r.squared); same(r$stdbeta, coef(m)["wt",1]*sd(mtcars$wt)/sd(mtcars$mpg))
    e = resid(lm(wt~hp, mtcars)); same(r$r.partial, cor(resid(lm(mpg~hp, mtcars)), e)); same(r$r.spartial, cor(mtcars$mpg, e))
})

test_that("ez.logistics is a logistic regression", {
    r = quiet(ez.logistics(mtcars, "am", "mpg", covar="hp", report=FALSE)); m = coef(summary(glm(am~mpg+hp, binomial, mtcars)))
    same(r$odds_ratio, exp(m["mpg",1])); same(r$p, m["mpg",4])
})

test_that("the tests take a cmd or columns", {
    for (cmd in c("am~mpg+hp","am ~ mpg + hp")) expect_equal(quiet(ez.logistics(mtcars, cmd, report=FALSE)), quiet(ez.logistics(mtcars, "am", "mpg", covar="hp", report=FALSE)))
    for (cmd in c("am~cyl","am ~ cyl")) expect_equal(quiet(ez.fishers(cars2(), cmd, report=FALSE)), quiet(ez.fishers(cars2(), "am", "cyl", report=FALSE)))
    expect_equal(quiet(ez.lms(mtcars,"mpg~wt+hp",model="lm")), quiet(ez.lms(mtcars,"mpg","wt",covar="hp",model="lm")))
    expect_equal(names(quiet(ez.lms(cars2(),"mpg~wt|am",model="lm"))), c("ALL","auto","manual"))
    # y as a selection with "|" is not a cmd if x is given
    expect_equal(quiet(ez.lms(mtcars,"starts_with('mp') | starts_with('ws')","wt",model="lm",report=FALSE))$y |> sort(), "mpg")
    for (f in list(ez.lms, ez.anovas1b, ez.logistics, ez.fishers)) expect_error(f(mtcars,"mpg"), "cannot be used here")
    expect_error(ez.fishers(cars2(),"am~cyl+vs"), "cannot be used here")
})

test_that("ez.fishers has the fisher and chi-square tests", {
    r = quiet(ez.fishers(cars2(), "am", c("cyl","vs"), report=FALSE)); r = r[match(c("cyl","vs"), r$x),]
    for (i in 1:2) {
        t = table(mtcars$am, mtcars[[r$x[i]]]); x = suppressWarnings(chisq.test(t))
        same(r$p[i], fisher.test(t)$p.value)
        if (i==1) {same(r$chisq[i], x$statistic); same(r$p.chisq[i], x$p.value)}
    }
    same(r$odds_ratio[2], fisher.test(table(mtcars$am, mtcars$vs))$estimate)
})

test_that("corrected p values are those of p.adjust", {
    r = quiet(ez.lms(mtcars, "mpg", c("wt","hp","qsec","drat"), model="lm", report=FALSE))
    same(r$bonferroni, p.adjust(r$p, "bonferroni")); same(r$fdr, p.adjust(r$p, "fdr"))
})

test_that("correlations, z scores, effect sizes and d'", {
    same(as.matrix(quiet(ez.r(mtcars[1:4]))), cor(mtcars[1:4]))
    same(as.vector(ez.scale(mtcars$mpg)), as.vector(scale(mtcars$mpg))); same(ez.se(mtcars$mpg), sd(mtcars$mpg)/sqrt(32))
    same(as.vector(ez.zresidize(mtcars,"mpg",c("wt","hp"))$mpg), as.vector(scale(resid(lm(mpg~wt+hp, mtcars)))))
    # hits 10 of 15, false alarms 3 of 15
    same(ez.dprime(10,3,5,12,adjusted=FALSE)$dprime, qnorm(10/15)-qnorm(3/15))
    t = t.test(mpg~am, mtcars, var.equal=TRUE); s = split(mtcars$mpg, mtcars$am)
    d = quiet(ez.es.t(m1=mean(s[[1]]),s1=sd(s[[1]]),n1=19,m2=mean(s[[2]]),s2=sd(s[[2]]),n2=13)); same(d, quiet(ez.es.t(t=t$statistic,n1=19,n2=13)))
})
