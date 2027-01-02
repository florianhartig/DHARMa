# Dispersion test (#663) with the true parameters and one random effect (RE) per observation, correlated in time (ar1), or one per group (iid): which REs make the test reject?
# Three sets of simulations for the same data: REs predicted by glmmTMB (their mode), exact posterior mean of the REs, and draws from the posterior of the REs (Metropolis algorithm; spread around the fitted value)
# Rscript 663_ar1.R <setting 1-12: family, ar1 or iid, groups x times> <data sets> <SD of the REs> <residual SD or scale of t> <intercept> <df of t> <library with DHARMa>
# Results in 663.md: settings 2 (t, ar1, 100 x 4) and 9 (Poisson, ar1, 50 x 10), 40 data sets, seeds 1-40. R 4.6.2, glmmTMB 1.1.15.2
a=commandArgs(TRUE);k=as.integer(a[1]);suppressMessages({library(DHARMa,lib.loc=a[7]);library(glmmTMB)});q=function(e)suppressMessages(suppressWarnings(e))
SD=as.numeric(a[3]);SC=as.numeric(a[4]);B0=as.numeric(a[5]);DF=as.numeric(a[6]);S=expand.grid(fam=c("gaussian","t","poisson"),str=c("ar1","iid"),des=c("100x4","50x10"),stringsAsFactors=FALSE);s=S[k,];G=if(s$des=="100x4")100 else 50;m=400/G*(if(G==50)1.25 else 1);phi=if(s$str=="ar1")0.7 else 0;sd=SD;N=as.integer(a[2])
# exact posterior mean of the REs for Gaussian; for t and Poisson by Gibbs/Metropolis per group (true parameters)
R=matrix(sd^2*phi^abs(outer(1:m,1:m,"-")),m);if(s$str=="iid")R=matrix(sd^2,m,m)+diag(1e-8,m);Q=solve(R);L=t(chol(R))
post=function(y,f,it=1500){ Y=matrix(y,m);F=matrix(f,m);b=matrix(0,m,G);ll=function(b)colSums(switch(s$fam,gaussian=dnorm(Y,F+b,log=TRUE),t=(dt((Y-F-b)/SC,DF,log=TRUE)),poisson=dpois(Y,exp(F+b),log=TRUE)));l=ll(b);S=0;n=0;D=vector("list",250);j=0
  for(i in 1:(it*10)){ beta=if(i%%2)0.5 else 0.15;p=sqrt(1-beta^2)*b+beta*(L%*%matrix(rnorm(m*G),m));lp=ll(p);ac=log(runif(G))<lp-l;b[,ac]=p[,ac];l[ac]=lp[ac];if(i>it){S=S+b;n=n+1;if(i%%50==0&&j<250){j=j+1;D[[j]]=b}}}; list(mean=c(S/n),draws=D[seq_len(j)])}
res=t(sapply(1:N,function(i){set.seed(i);g=factor(rep(1:G,each=m));tt=factor(rep(1:m,G));x=runif(G*m,-1,1);b=c(L%*%matrix(rnorm(m*G),m));f=B0+x;e=f+b;n=G*m
  y=switch(s$fam,gaussian=rnorm(n,e),t=e+SC*rt(n,DF),poisson=rpois(n,exp(e)))
  st=list(beta=c(B0,1),theta=if(s$str=="ar1")c(log(sd),phi/sqrt(1-phi^2)) else log(sd));mp=list(beta=factor(c(NA,NA)),theta=factor(rep(NA,length(st$theta))))
  if(s$fam!="poisson"){st$betadisp=log(SC);mp$betadisp=factor(NA)};if(s$fam=="t"){st$psi=log(DF);mp$psi=factor(NA)}
  form=if(s$str=="ar1")y~x+ar1(tt+0|g) else y~x+(1|g);M=q(glmmTMB(form,data.frame(y,x,g,tt),switch(s$fam,gaussian=gaussian(),t=t_family(),poisson=poisson()),start=st,map=mp))
  r=q(simulateResiduals(M,seed=i));T=function(r){t=q(testDispersion(r,plot=FALSE));c(t$statistic,t$p.value)}
  sim=function(mu)switch(s$fam,gaussian=rnorm(n*250,mu),t=mu+SC*rt(n*250,DF),poisson=rpois(n*250,exp(mu)))
  P=post(y,f);r2=r;r2$simulatedResponse=matrix(sim(f+P$mean),n);fx=if(s$fam=="poisson")exp(f) else f;r2$fittedPredictedResponse=fx;r3=r2;r3$simulatedResponse=matrix(sim(f+b),n)
  PD=matrix(NA,n,250);dd=P$draws;for(j in 1:250)PD[,j]=switch(s$fam,gaussian=NA,t=f+c(dd[[j]])+SC*rt(n,DF),poisson=rpois(n,exp(f+c(dd[[j]]))));r4=r2;r4$simulatedResponse=PD;r4$simulateREs="unconditional";mode=predict(M)-f;c(T(r),T(r2),T(r4),cor(mode,P$mean),sd(mode)/sd(P$mean),mean(apply(r$simulatedResponse,1,var))/mean(apply(r2$simulatedResponse,1,var)))}))
fl=function(j)paste0(round(100*mean(res[,j+1]<=.05&res[,j]>1)),"/",round(100*mean(res[,j+1]<=.05&res[,j]<1)))
cat(unlist(s),"| glmmTMB REs: ratio",round(mean(res[,1]),3),fl(1),"| posterior mean: ratio",round(mean(res[,3]),3),fl(3),"| cor",round(mean(res[,7]),3),"sd ratio",round(mean(res[,8]),3),"var ratio",round(mean(res[,9]),3),"| draws: ratio",round(mean(res[,5]),3),fl(5),"\n")
