# Default dispersion test (#663) with the TRUE parameters (fixed via start and map in glmmTMB), conditional simulations at the predicted REs: is the test itself correct, without errors of the fit?
# Rscript 663_trueParameters.R <data sets> <workers> <library with DHARMa>; prints % flagged as over/underdispersed and writes trueParameters.rds to the working directory. Seeds: 1 to <data sets> in each setting
# pkg: testDispersion(); est: variance function of the mean only; K: with the number of trials (chosen for 0.6.0); estS, KS: divided by the standard error over the RE groups, limited to the maximum in the simulations (rejected)
# zmean, zsd: difference of the observed spread (K) to the mean of the simulations, in standard deviations of the simulations. R 4.6.2, glmmTMB 1.1.15.2, lme4 2.1.0, mgcv 1.9-4
a=commandArgs(TRUE);N=as.integer(a[1]);W=as.integer(a[2]);lib=normalizePath(a[3]);Sys.setenv(OMP_NUM_THREADS="1")
s=function(fam,G,m,b0,K="1",par=1,sd=1)data.frame(fam,G,m,b0,K,par,sd)
set=rbind(s("binomial",300,2,0,"30",sd=2),s("binomial",300,2,0,"30",sd=4),s("binomial",200,5,-2,"30"),s("betabinomial",300,2,0,"30",sd=4),s("betabinomial",200,5,0,"30"),s("betabinomial",1000,2,0,"2",par=5,sd=2),s("betabinomial",200,5,0,"10",par=5),s("binomial",200,5,-4,"2"),s("binomial",300,5,0,"1"),
 s("poisson",1000,2,-3,sd=.7),s("poisson",200,5,-3,sd=.7),s("poisson",100,5,1,sd=.7),s("nbinom2",500,3,1),s("nbinom2",300,3,1,par=5),s("Gamma",300,3,1))
run=function(i,s,lib){suppressMessages({library(DHARMa,lib.loc=lib);library(glmmTMB)});q=function(e)suppressMessages(suppressWarnings(e))
 set.seed(i);n=s$G*s$m;K=if(s$K=="30")sample(30,n,TRUE) else rep(as.numeric(s$K),n);g=rep(seq_len(s$G),s$m);x=runif(n,-1,1);e=s$b0+x+rnorm(s$G,sd=s$sd)[g];mu=exp(e);p=plogis(e)
 y=switch(s$fam,poisson=rpois(n,mu),binomial=rbinom(n,K,p),betabinomial=rbinom(n,K,rbeta(n,p*s$par,(1-p)*s$par)),nbinom2=rnbinom(n,mu=mu,size=s$par),Gamma=rgamma(n,s$par,s$par/mu)); bin=grepl("bin",s$fam)&&s$fam!="nbinom2"
 st=list(beta=c(s$b0,1),theta=log(s$sd));if(!s$fam%in%c("poisson","binomial"))st$betadisp=if(s$fam=="Gamma")-log(s$par) else log(s$par)
 M=q(glmmTMB(if(bin&&any(K>1))cbind(y,f)~x+(1|g) else y~x+(1|g),data.frame(x,y,f=K-y,g=factor(g)),switch(s$fam,poisson=poisson(),binomial=binomial(),betabinomial=glmmTMB::betabinomial(),nbinom2=glmmTMB::nbinom2(),Gamma=Gamma("log")),start=st,map=lapply(st,function(v)factor(rep(NA,length(v))))))
 r=q(simulateResiduals(M,seed=i));now=q(testDispersion(r,plot=FALSE));Y=cbind(r$observedResponse,r$simulatedResponse);f=r$fittedPredictedResponse;if(bin&&max(f)<=1)f=f*K;m=rowMeans(Y);c=(f+m)/2;c=c+mean(m-c);S=Y[,-1];sm=rowMeans(S);v=rowMeans((S-sm)^2);t=colSums(Y-m)
 stat=function(useK){ if(useK&&length(unique(K))>1){X=cbind(sm,sm^2,K*sm,sm^2/K);F=cbind(f,f^2,K*f,f^2/K)}else{X=cbind(sm,sm^2);F=cbind(f,f^2);K=rep(1,n)};k=ncol(X)
  if(mean(resid(lm(sm~cbind(f,f^2)))^2)>2*mean(v)/250)X=cbind(X,F);b=coef(lm(v~X))[-1][1:4];if(k==2)b[3:4]=0;b[is.na(b)]=0
  sl=b[1]+2*b[2]*c+b[3]*K+2*b[4]*c/K;qu=max(mean(b[2]+b[4]/K),-1)
  e=Y-c;d=sweep(e,2,colMeans(e))^2-sl*(Y-m)-qu*sweep(Y-m,2,t/n,"*");d=d-rowMeans(d[,-1]);D=colSums(d);se=pmax(sqrt(colSums(rowsum(d,g)^2)),1e-9);D[abs(D)<1e-6*mean(colSums(e^2))]=0;cbind(D,D*base::c(1,min(se[1],max(se[-1]))/se[-1]))}
 T=cbind(stat(FALSE),stat(TRUE));colnames(T)=base::c("est","estS","K","KS");pv=function(x){x=signif(x,8);u=x[-1];x=x[1];sign(x-mean(u)+1e-300)*min(1,2*(min(sum(u>=x),sum(u<=x))+1)/251)}
 base::c(pkg=unname(sign(now$statistic-1+1e-12)*now$p.value),apply(T,2,pv),z=unname((T[1,"K"]-mean(T[-1,"K"]))/sd(T[-1,"K"])))}
J=expand.grid(i=1:N,j=1:nrow(set));set.seed(1);J=J[sample(nrow(J)),];cl=parallel::makePSOCKcluster(W);st=Sys.time();z=parallel::clusterApplyLB(cl,1:nrow(J),function(k,run,J,set,lib)tryCatch(run(J$i[k],set[J$j[k],],lib),error=function(e)conditionMessage(e)),run,J,set,lib);parallel::stopCluster(cl);print(Sys.time()-st)
ok=vapply(z,is.numeric,TRUE);print(table(substr(unlist(z[!ok]),1,120)));Z=do.call(rbind,z[ok]);J=J[ok,];saveRDS(list(set,J,Z),"trueParameters.rds");options(width=180)
print(cbind(set,t(sapply(1:nrow(set),function(j){x=Z[J$j==j,,drop=FALSE];c(apply(x[,1:5],2,function(p)sprintf("%.0f/%.0f",100*mean(p>0&p<=.05),100*mean(p<0&p>=-.05))),zmean=round(mean(x[,6],na.rm=TRUE),2),zsd=round(sd(x[,6],na.rm=TRUE),2))}))),row.names=FALSE)
