library(bambaganaCI)
out <- commandArgs(TRUE)[1L]
pgrid <- seq(.001,.999,.001)
sizes <- c(1L,5L,10L,20L,50L,100L)
mode <- match.arg(Sys.getenv("BAMBAGANACI_REPLAY_MODE", "full"), c("full", "smoke"))
M <- if (mode == "full") 1200L else 60L
B <- if (mode == "full") 999L else 399L
half <- function(v) c(v$lower,v$upper)
lohi <- function(p,n,method){
  x<-sapply(0:n,function(i) half(proportion_ci(i,n,method=method)))
  P<-outer(0:n,p,function(k,p)dbinom(k,n,p))
  keep<-outer(x[1,],p,"<=") & outer(x[2,],p,">=")
  colSums(P*keep)
}
coverage <- do.call(rbind,lapply(sizes,function(n)
  do.call(rbind,lapply(c("wilson","exact"),function(method)
    data.frame(n=n, p=pgrid, method=method, coverage=lohi(pgrid,n,method))))))
write.csv(coverage,file.path(out,"binomial-coverage-grid.csv"),row.names=FALSE)
z <- do.call(rbind,lapply(split(coverage,list(coverage$n,coverage$method)),function(x) x[which.min(x$coverage),]))
write.csv(z,file.path(out,"binomial-coverage-min.csv"),row.names=FALSE); print(z,row.names=FALSE)
stopifnot(all(coverage$coverage[coverage$method=="exact"] >= .95 - 1e-10))
rejection<-do.call(rbind,lapply(sizes,function(n) {
  ps<-c(.01,.05,.1,.2,.5,.8,.9,.95,.99)
  data.frame(n=n,p=ps,type1=vapply(ps,function(p) {
    pval<-vapply(0:n,function(k)proportion_test(k,n,p)$p.value,0.0)
    sum(dbinom((0:n)[pval<=.05],n,p))
  },0.0))
}))
write.csv(rejection,file.path(out,"exact-binomial-type1.csv"),row.names=FALSE)
stopifnot(max(rejection$type1)<=.05+1e-10)
nc <- list()
for(design in list(c(5,10),c(10,10),c(20,30))) {
  n<-design[1]; m<-design[2]; comb<-expand.grid(x=0:n,y=0:m)
  ints<-vapply(seq_len(nrow(comb)),function(i)
    half(proportion_difference_ci(comb$x[i],n,comb$y[i],m,method="newcombe")),numeric(2))
  pp<-expand.grid(p=c(.01,.05,.1,.25,.5,.75,.9,.95,.99),q=c(.01,.05,.1,.25,.5,.75,.9,.95,.99))
  cv<-vapply(seq_len(nrow(pp)),function(i){
    d<-pp$p[i]-pp$q[i]; probs<-dbinom(comb$x,n,pp$p[i])*dbinom(comb$y,m,pp$q[i])
    sum(probs[ints[1,]<=d & ints[2,]>=d])
  },0.0)
  nc[[length(nc)+1L]]<-cbind(n1=n,n2=m,pp,coverage=cv)
}
nc<-do.call(rbind,nc);write.csv(nc,file.path(out,"newcombe-exact-grid.csv"),row.names=FALSE)
print(nc[order(nc$coverage)[1:4],],row.names=FALSE)

RNGkind("L'Ecuyer-CMRG");set.seed(1998)
seeds <- vector("list",5L); seeds[[1]] <- .Random.seed
for(i in 2:length(seeds)) seeds[[i]] <- parallel::nextRNGStream(seeds[[i-1]])
saveRDS(seeds,file.path(out,"rng-starts.rds"))
models<-c("Normal","Exponential centred","Student t(3) scaled")
cover_one<-function(j){
  assign(".Random.seed",seeds[[j]],envir=.GlobalEnv)
  n<-20; ref<-NULL
  cells<-lapply(seq_len(M),function(i){
    x<-switch(j,rnorm(n),rexp(n)-1,rt(n,3)/sqrt(3))
    ws<-character()
    found<-tryCatch(withCallingHandlers(compare_mean_ci(x,B=B,methods=c("t","percentile","bca")),
      warning=function(w){ws<<-c(ws,conditionMessage(w));invokeRestart("muffleWarning")}),error=identity)
    if(inherits(found,"error")){
      data.frame(rep=i,method=c("t","percentile","bca"),covered=NA,lower=NA,upper=NA,
        warning=paste(ws,collapse=" | "),error=conditionMessage(found))
    }else{
      data.frame(rep=i,method=found$method,covered=found$lower<=0 & found$upper>=0,
        lower=found$lower,upper=found$upper,warning=paste(ws,collapse=" | "),error="")
    }
  })
  z<-do.call(rbind,cells); z$model<-models[j]; z
}
valid_cores<-parallel::detectCores(logical=TRUE)
quota<-if(file.exists("/sys/fs/cgroup/cpu.max")) scan("/sys/fs/cgroup/cpu.max",what="",quiet=TRUE) else NULL
effective<-if(length(quota)==2&&quota[1]!="max")max(1,ceiling(as.numeric(quota[1])/as.numeric(quota[2]))) else valid_cores
cores<-min(length(models),max(1,if(is.finite(effective))effective else 1))
serial <- .Platform$OS.type == "windows" ||
  identical(Sys.getenv("BAMBAGANACI_REPLAY_SERIAL"), "1") || cores == 1L
results <- if (serial) lapply(seq_along(models), cover_one) else
  parallel::mclapply(seq_along(models), cover_one, mc.cores = cores, mc.set.seed = FALSE)
stopifnot(all(vapply(results, is.data.frame, logical(1L))))
data<-do.call(rbind, results)
write.csv(data,file.path(out,"bootstrap-trials.csv"),row.names=FALSE)
summary<-do.call(rbind,lapply(split(data,list(data$model,data$method)),function(z){
  k<-sum(!is.na(z$covered)); n<-nrow(z); s<-sum(z$covered,na.rm=TRUE)
  data.frame(model=z$model[1],method=z$method[1],valid=k,planned=n,failures=n-k,
    coverage_if_valid=if(k)s/k else NA,coverage_all=s/n,
    mcse_all=sqrt((s/n)*(1-s/n)/n),replicates_with_warning=sum(nzchar(z$warning)))
}))
write.csv(summary,file.path(out,"bootstrap-summary.csv"),row.names=FALSE); print(summary,row.names=FALSE)
stopifnot(nrow(data)==length(models)*M*3)
paired<-do.call(rbind,lapply(split(data,data$model),function(z){
  tt<-z[z$method=="t",]; bb<-z[z$method=="bca",]; stopifnot(identical(tt$rep,bb$rep))
  delta<-ifelse(is.na(bb$covered),0L,as.integer(bb$covered))-ifelse(is.na(tt$covered),0L,as.integer(tt$covered))
  data.frame(model=z$model[1],BCa_minus_t=mean(delta),paired_MCSE=sd(delta)/sqrt(length(delta)))
})); write.csv(paired,file.path(out,"bootstrap-paired.csv"),row.names=FALSE);print(paired,row.names=FALSE)
assign(".Random.seed",seeds[[4]],envir=.GlobalEnv)
N <- if (mode == "full") 6000L else 600L
n1<-8L; n2<-30L
write.csv(data.frame(mode=mode, outer_replicates=M, bootstrap_resamples=B,
                     unequal_groups_replicates=N, workers=if(serial) 1L else cores),
          file.path(out,"replay-settings.csv"), row.names=FALSE)
if (mode == "smoke") stopifnot(!any(nzchar(data$error)))
x<-matrix(rnorm(n1*N,sd=3), nrow=n1); y<-matrix(rnorm(n2*N),nrow=n2)
diff<-colMeans(x)-colMeans(y)
col_var<-function(x) colSums(sweep(x,2,colMeans(x),"-")^2)/(nrow(x)-1)
s1<-col_var(x);s2<-col_var(y); v1<-s1/n1; v2<-s2/n2
dfw<-(v1+v2)^2/(v1^2/(n1-1)+v2^2/(n2-1))
dec<-cbind(Welch=abs(diff)>qt(.975,dfw)*sqrt(v1+v2),Pooled=abs(diff)>qt(.975,n1+n2-2)*sqrt(((n1-1)*s1+(n2-1)*s2)/(n1+n2-2)*(1/n1+1/n2)))
r<-data.frame(method=colnames(dec),type1=colMeans(dec), N=N)
r$mcse<-sqrt(r$type1*(1-r$type1)/N);write.csv(r,file.path(out,"unequal-groups-stress.csv"),row.names=FALSE);print(r,row.names=FALSE)
