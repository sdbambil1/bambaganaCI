library(bambaganaCI)
out <- commandArgs(TRUE)[1L]
checks <- list()
check <- function(method, reference, code) {
  warnings <- character()
  result <- tryCatch(withCallingHandlers({force(code); "PASS"}, warning = function(w) {
    warnings <<- c(warnings, conditionMessage(w)); invokeRestart("muffleWarning")
  }), error = function(e) conditionMessage(e))
  checks[[length(checks) + 1L]] <<- data.frame(method, reference,
    status = if (identical(result,"PASS")) "PASS" else "FAIL",
    detail = if (identical(result,"PASS")) "" else result,
    warnings = paste(unique(warnings), collapse = " | "))
}
eq <- function(x,y,tol=1e-9) {
  z <- all.equal(unname(x),unname(y),tolerance=tol,check.attributes=FALSE)
  if (!isTRUE(z)) stop(paste(z,collapse="; "),call.=FALSE)
}
bounds <- function(x) c(x$lower,x$upper)
ci <- function(x) c(x$estimate,bounds(x))
test <- function(a,b) {
  eq(c(a$statistic,a$p.value), c(b$statistic,b$p.value))
  if (length(b$conf.int)) eq(as.numeric(a$conf.int),as.numeric(b$conf.int))
}
x <- c(2,4,5,6,8,9,11,17,20,24,27,33)
y <- c(-2,3,2,10,5,7,9,10,12,8,15,17)
z <- c(0,1,5,7,10,15,16,28,29)
g <- as.numeric(x); mu <- 3; C <- .91; a <- (1-C)/2
s <- sqrt(sum((x-mean(x))^2)/(length(x)-1))
d <- x-y; sx <- var(x); sy <- var(z)
cp <- function(k,n,level=.95) {
  tail <- (1-level)/2
  c(if(k==0) 0 else qbeta(tail,k,n-k+1), if(k==n) 1 else qbeta(1-tail,k+1,n-k))
}
wil <- function(k,n,level=.95) {
  p <- k/n; zz <- qnorm((1+level)/2)
  pmax(0,pmin(1,(p + zz^2/(2*n) + c(-1,1)*zz*sqrt(p*(1-p)/n+zz^2/(4*n^2)))/(1+zz^2/n)))
}
newcombe <- function(k,n,j,m,level) {
  p <- k/n; q <- j/m; u <- wil(k,n,level); v <- wil(j,m,level)
  p-q+c(-sqrt((p-u[1])^2+(v[2]-q)^2),sqrt((u[2]-p)^2+(q-v[1])^2))
}
check("describe_numeric","centred variance and R order statistics",{
  h<-describe_numeric(x);eq(as.numeric(h),c(length(x),mean(x),median(x),s,s*s,min(x),max(x),quantile(x,c(.25,.75))))})
check("mean_se","centred sample variance divided by n",{eq(mean_se(x),s/sqrt(length(x)))})
check("mc_se","Bernoulli Monte Carlo plug-in formula",{eq(mc_se(94,100),sqrt(.94*.06/100));eq(mc_se(0,100),0)})
check("ci_width","difference of endpoints",{eq(ci_width(-3,2),5)})
check("ci_contains","inclusive coverage indicator",{stopifnot(ci_contains(1,2,1),ci_contains(1,2,2),!ci_contains(1,2,3))})
check("mean_t_ci","Student pivot and translation/scale invariance",{
  q<-c(-1,1)*qt(1-a,length(x)-1)*s/sqrt(length(x))
  eq(bounds(mean_t_ci(x,C)),mean(x)+q)
  eq(ci(mean_t_ci(101+7*x,C)),101+7*ci(mean_t_ci(x,C)))
})
check("mean_z_ci","known-sigma normal pivot",{eq(bounds(mean_z_ci(x,8,C)), mean(x)+qnorm(c(a,1-a))*8/sqrt(length(x)))})
check("median_ci","hand-enumerated order statistic confidence and tiny-n guard",{
  n<-length(x); k<-max((1:(n%/%2))[vapply(1:(n%/%2),function(j) sum(choose(n,j:(n-j)))/2^n >= C,logical(1))])
  r<-median_ci(x,C);eq(bounds(r),sort(x)[c(k,n-k+1)])
  eq(r$minimum_coverage,sum(choose(n,k:(n-k)))/2^n)
  eq(bounds(suppressWarnings(median_ci(c(1,2)))),c(-Inf,Inf))
})
check("variance_ci","chi-square quantile inversion",{eq(bounds(variance_ci(x,C)),((length(x)-1)*sx)/qchisq(c(1-a,a),length(x)-1))})
check("sd_ci","monotone square-root transform of independent variance reference",{eq(bounds(sd_ci(x,C)),sqrt(((length(x)-1)*sx)/qchisq(c(1-a,a),length(x)-1)))})
check("proportion_ci","Wilson score inversion and Clopper–Pearson beta quantiles",{
  for(k in c(0,3,10)){eq(bounds(proportion_ci(k,10,C,"wilson")),wil(k,10,C));eq(bounds(proportion_ci(k,10,C,"exact")),cp(k,10,C))}
})
check("mean_difference_ci","Welch and pooled R intervals, with contrast reversal",{
  for(v in c(FALSE,TRUE)){
    h<-mean_difference_ci(x,z,C,var_equal=v);b<-mean_difference_ci(z,x,C,var_equal=v)
    eq(bounds(h),as.numeric(t.test(x,z,var.equal=v,conf.level=C)$conf.int))
    eq(ci(b),-ci(h)[c(1,3,2)])
  }
})
check("paired_mean_ci","one-sample Student pivot on within-pair differences",{eq(bounds(paired_mean_ci(x,y,C)),as.numeric(t.test(d,conf.level=C)$conf.int))})
check("proportion_difference_ci","Newcombe independent score bounds and base R legacy",{
  for(k in c(0,3,10)) for(j in c(0,4,12)) {
    q<-proportion_difference_ci(k,10,j,12,C,method="newcombe")
    eq(bounds(q),newcombe(k,10,j,12,C))
    eq(ci(proportion_difference_ci(j,12,k,10,C,method="newcombe")),-ci(q)[c(1,3,2)])
  }
  eq(bounds(proportion_difference_ci(13,30,22,42,C)),as.numeric(prop.test(c(13,22),c(30,42),conf.level=C)$conf.int))
})
check("variance_ratio_ci","F pivot plus reciprocal contrast",{
  eq(bounds(variance_ratio_ci(x,z,C)),(sx/sy)/qf(c(1-a,a),length(x)-1,length(z)-1))
  eq(bounds(variance_ratio_ci(z,x,C)),1/rev(bounds(variance_ratio_ci(x,z,C))))
})
check("mean_test","one-sample t statistic and R p-values across alternatives",{
  for(tail in c("less","greater","two.sided"))test(mean_test(x,mu,tail,C),t.test(x,mu=mu,alternative=tail,conf.level=C))
})
check("paired_mean_test","ordinary t test applied to the differences with a nonzero null",{
  for(tail in c("less","greater","two.sided"))test(paired_mean_test(x,y,mu,tail,C),t.test(d,mu=mu,alternative=tail,conf.level=C))
})
check("two_mean_test","base R Welch and pooled tests with nonzero null",{
  for(v in c(FALSE,TRUE)) for(tail in c("less","greater","two.sided"))
    test(two_mean_test(x,z,mu,tail,C,var_equal=v),t.test(x,z,mu=mu,alternative=tail,conf.level=C,var.equal=v))
})
check("proportion_test","exact binomial point-mass and tail construction",{
  n<-15; k<-3; p<-0.42; probs<-dbinom(0:n,n,p)
  q<-probs[k+1]
  eq(proportion_test(k,n,p)$p.value,sum(probs[probs<=q*(1+1e-7)]))
  eq(proportion_test(k,n,p,alternative="greater")$p.value,sum(probs[(k+1):(n+1)]))
})
check("two_proportion_test","base R score test with and without continuity correction",{
  for(cc in c(TRUE,FALSE))test(two_proportion_test(13,30,22,42,conf=C,correct=cc),prop.test(c(13,22),c(30,42),conf.level=C,correct=cc))
})
check("variance_test","chi-square tail calculation",{q<-(length(x)-1)*sx/17
  for(t in c("two.sided","less","greater")){
    v<-c(two.sided=2*min(pchisq(q,length(x)-1),pchisq(q,length(x)-1,lower.tail=FALSE)),less=pchisq(q,length(x)-1),greater=pchisq(q,length(x)-1,lower.tail=FALSE))
    eq(variance_test(x,17,t)$p.value,v[t])
  }
})
check("variance_ratio_test","base R F test including nonunit null",{test(variance_ratio_test(x,z,ratio=1.4,conf=C),var.test(x,z,ratio=1.4,conf.level=C))})
check("correlation_test","base R Pearson, Spearman and Kendall tests",{
  for(m in c("pearson","spearman","kendall"))test(suppressWarnings(correlation_test(x,y,method=m,conf=C)),suppressWarnings(cor.test(x,y,method=m,conf.level=C)))
})
check("chisq_independence_test","Pearson statistic from the expected-margin product",{
  t<-matrix(c(23,30,21,31,34,52),nrow=2); e<-outer(rowSums(t),colSums(t))/sum(t)
  q<-sum((t-e)^2/e); r<-chisq_independence_test(t,FALSE)
  eq(r$expected,e);eq(r$statistic,q);eq(r$p.value,pchisq(q,2,lower.tail=FALSE))
})
check("sign_test","conditional count/sign tail with ties excluded",{
  h<-c(1,2,2,3,4,5,6,9);r<-sign_test(h,2,alternative="greater")
  eq(r$estimate,5/6);eq(r$p.value,sum(dbinom(5:6,6,.5)))
})
check("wilcoxon_one_test","base R asymptotic signed ranks including ties/nonzero null",{
  h<-c(1,2,2,3,4,5,6,9);test(wilcoxon_one_test(h,mu=2,exact=FALSE),wilcox.test(h,mu=2,exact=FALSE))
})
check("wilcoxon_two_test","base R rank-sum with ties and unequal group sizes",{
  test(wilcoxon_two_test(x,z,mu=2,exact=FALSE),wilcox.test(x,z,mu=2,exact=FALSE))
})
check("wilcoxon_paired_test","equivalence to one-sample signed ranks on differences",{
  test(wilcoxon_paired_test(x,y,mu=2,exact=FALSE),wilcox.test(d,mu=2,exact=FALSE))
})
check("covariance_estimate","centred cross-product divided by n minus one",{eq(covariance_estimate(x,y),sum((x-mean(x))*(y-mean(y)))/(length(x)-1))})
check("correlation_estimate","centred Pearson, tied Spearman ranks, and base Kendall",{
  pear<-function(a,b) { a<-a-mean(a);b<-b-mean(b);sum(a*b)/sqrt(sum(a*a)*sum(b*b)) }
  eq(correlation_estimate(x,y),pear(x,y));eq(correlation_estimate(x,y,"spearman"),pear(rank(x),rank(y)));eq(correlation_estimate(x,y,"kendall"),cor(x,y,method="kendall"))
})
check("correlation_ci","Fisher transform, Gaussian quantiles and back-transform",{
  r<-cor(x,y);eq(bounds(correlation_ci(x,y,C)),tanh(atanh(r)+qnorm(c(a,1-a))/sqrt(length(x)-3)))
})
cars_data<-datasets::cars
check("ols_fit","independent centred normal equations for simple regression",{
  co<-sum((cars_data$speed-mean(cars_data$speed))*(cars_data$dist-mean(cars_data$dist)))/sum((cars_data$speed-mean(cars_data$speed))^2)
  eq(coef(ols_fit(dist~speed,cars_data)),c(mean(cars_data$dist)-co*mean(cars_data$speed),co))
})
m<-ols_fit(dist~speed,cars_data)
check("ols_coef_ci","Student quantile and diagonal of coefficient covariance",{
  hw<-qt(1-a,df.residual(m))*sqrt(diag(vcov(m)))
  eq(ols_coef_ci(m,C),cbind(coef(m)-hw,coef(m)+hw))
})
check("ols_predict_ci","mean and individual prediction variance computed independently",{
  w<-c(1,20); center<-sum(w*coef(m)); sm<-drop(t(w)%*%vcov(m)%*%w); ss<-sum(residuals(m)^2)/df.residual(m); crit<-qt(1-a,df.residual(m))
  for(k in c("confidence","prediction")) {
    spread<-crit*sqrt(sm+ss*(k=="prediction"))
    eq(as.numeric(ols_predict_ci(m,data.frame(speed=20),C,k)),c(center,center-spread,center+spread))
  }
})
pdat<-datasets::PlantGrowth
fm<-anova_oneway(pdat$weight,pdat$group)
check("anova_oneway","between / within mean-squares computed from group data",{
  groups<-split(pdat$weight,pdat$group); ns<-lengths(groups); av<-vapply(groups,mean,0.0)
  ssw<-sum(vapply(groups,function(v) sum((v-mean(v))^2),0.0)); ssb<-sum(ns*(av-mean(pdat$weight))^2)
  eq(summary(fm)[[1]][["F value"]][1],(ssb/2)/(ssw/27))
})
check("anova_tukey","balanced studentised-range interval versus manual formula",{
  tab<-anova_tukey(fm,C)$group; v<-with(pdat,tapply(weight,group,mean))
  MSE<-sum(residuals(fm)^2)/27; h<-qtukey(C,3,27)*sqrt(MSE/10); q<-unname(v[3]-v[2])
  eq(tab["trt2-trt1",c("diff","lwr","upr")],c(q,q-h,q+h))
})
check("mean_power","noncentral t tails for two-sided one-, two-, and paired designs",{
  for(typ in c("one.sample","two.sample","paired")) {
    g<-if(typ=="two.sample") 2 else 1; n<-16; delta<-.6; df<-(n-1)*g
    c0<-qt(.975,df); nc<-delta*sqrt(n/g)
    eq(mean_power(n,delta,type=typ)$power,pt(-c0,df,ncp=nc)+pt(c0,df,ncp=nc,lower.tail=FALSE))
  }
})
check("sample_size_mean","independent exhaustive integer search using noncentral t power",{
  for(typ in c("one.sample","two.sample","paired")) {
    g<-if(typ=="two.sample") 2 else 1; target<-.8
    po<-function(n) {df<-g*(n-1); q<-qt(.975,df); nc<-.6*sqrt(n/g); pt(-q,df,ncp=nc)+pt(q,df,ncp=nc,lower.tail=FALSE)}
    grid<-2:200; p<-vapply(grid,po,0.0); n<-grid[which(p>=target)[1]]
    rr<-sample_size_mean(.6,power=target,type=typ);eq(rr$n,n);eq(rr$achieved_power,po(n))
  }
})
Bref<-1999; set.seed(1998)
br<-boot::boot(x,function(d,i) mean(d[i]),R=Bref,sim="ordinary",simple=TRUE,parallel="no")
draws<-as.numeric(br$t); bca_ref<-function(r,level)as.numeric(boot::boot.ci(r,conf=level,type="bca",index=1L,L=(x-mean(x))/max(abs(x-mean(x))))$bca[1,4:5])
check("bootstrap_mean_ci","rebuild basic/normal/percentile limits; BCa via boot reference",{
  for(m in c("percentile","basic","normal","bca")){
    set.seed(1998); r<-bootstrap_mean_ci(x,B=Bref,conf=C,method=m)
    q<-quantile(r$bootstrap_means,c(a,1-a),names=FALSE)
    ref<-switch(m,percentile=q,basic=2*mean(x)-rev(q),
                normal=2*mean(x)-mean(r$bootstrap_means)+qnorm(c(a,1-a))*sd(r$bootstrap_means),
                bca=bca_ref(br,C))
    eq(bounds(r),ref);eq(r$bootstrap_se,sd(r$bootstrap_means))
    if(m=="bca")eq(r$bootstrap_means,draws)
  }
})
check("compare_mean_ci","five interval limits against one independent shared boot run",{
  set.seed(1998); r<-compare_mean_ci(x,B=Bref,conf=C)
  q<-quantile(draws,c(a,1-a),names=FALSE)
  pp<-rbind(percentile=q,basic=2*mean(x)-rev(q),
    normal=2*mean(x)-mean(draws)+qnorm(c(a,1-a))*sd(draws),
    bca=bca_ref(br,C),t=as.numeric(t.test(x,conf.level=C)$conf.int))
  eq(as.matrix(r[,c("lower","upper")]),pp[r$method,])
})
records<-do.call(rbind,checks)
exports<-setdiff(getNamespaceExports("bambaganaCI"),c("bambagana","bambagana_read","bambagana_check",
  "bambagana_analyse","bambagana_catalog","bambagana_show","bambagana_sensitivity"))
stopifnot(length(exports)==40L, nrow(records)==40L, setequal(exports,records$method))
write.csv(records,file.path(out,"method-checks.csv"),row.names=FALSE)
print(table(records$status));print(subset(records,status!="PASS" | nzchar(warnings)),row.names=FALSE)

stopifnot(all(records$status == "PASS"))
