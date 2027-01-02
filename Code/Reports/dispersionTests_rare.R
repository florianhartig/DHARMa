# Dispersion tests for rare events with many small groups: comparison of the candidates for 0.6.0 (#663, #707)
# Rscript dispersionTests_rare.R <data sets> <workers>; writes dispersionTests_rare.csv (% of data sets with p <= 0.05; 200 data sets, about 12 minutes with 13 workers)
# Poisson, binomial (K trials) and nbinom2 models with x and a random intercept (SD 0.7); parameters fitted with glmmTMB or true ("fit", "true"); the REs are always predicted from the data
# data: correct, overdispersed (normal noise on the link scale) or underdispersed (more regular than the model). Seeds: 1 to <data sets> in each setting. R 4.6.2, glmmTMB 1.1.15.2
# se: test of 0.6.0 (around the prediction with REs, plus the squared standard errors; theoretical variance function, only the REs are uncertain)
# current: rejected version of 0.6.0 (midpoint, corrected with the variance function); greater: the same, only overdispersion; v051: fixed REs, 0.5.1; midpoint: development version;
# scaled: current, observed value divided by its relative standard error over groups; drawn: REs drawn from their distribution given the data, scatter around the prediction without REs; newREs: new REs
a=commandArgs(TRUE);N=as.integer(a[1]);W=as.integer(a[2]);Sys.setenv(OMP_NUM_THREADS="1")
s=function(name,fam,G,m,b0,K=1,th=1,noise=.5)data.frame(name,fam,G,m,b0,K,th,noise)
set=rbind(s("P rare 1000x2","pois",1000,2,-3,noise=.9),s("P rare 300x5","pois",300,5,-3,noise=.9),s("P rare 200x2","pois",200,2,-3,noise=.9),s("B2 rare 1000x2","binom",1000,2,-3,2,noise=.9),s("B10 rare 300x3","binom",300,3,-4,10,noise=.9),
 s("P 500x3","pois",500,3,1),s("B10 500x3","binom",500,3,0,10),s("NB 500x3","nb",500,3,1,noise=.8))
J0=merge(set,expand.grid(how=c("true","fit"),data=c("correct","over","under"),stringsAsFactors=FALSE));J0=J0[!(J0$data=="under"&J0$fam=="nb"),]
run=function(i,x,S=250,sd=.7){set.seed(i);G=x$G;m=x$m;n=G*m;g=rep(1:G,m);X=runif(n,-1,1);K=x$K;fam=x$fam;th=x$th
 mu=function(e)if(fam=="binom")K*plogis(e)else exp(pmin(e,20));sim=function(M,th)switch(fam,pois=rpois(n,M),binom=rbinom(n,K,M/K),rnbinom(n,mu=M,size=th))
 e=x$b0+X+rnorm(G,0,sd)[g]+(if(x$data=="over")rnorm(n,0,x$noise)else 0);M=mu(e)
 y=if(x$data!="under")sim(M,th)else if(x$b0< -1&&fam=="pois")rbinom(n,1,pmin(M,1)) else {u=runif(n,.1,.9);if(fam=="pois")qpois(u,M)else qbinom(u,K,M/K)}
 if(x$how=="fit"){q=function(e)suppressMessages(suppressWarnings(e));D=data.frame(y,f=K-y,X,g=factor(g))
  F=q(glmmTMB::glmmTMB(if(fam=="binom")cbind(y,f)~X+(1|g)else y~X+(1|g),D,switch(fam,pois=poisson(),binom=binomial(),glmmTMB::nbinom2())))
  be=glmmTMB::fixef(F)$cond;sd=max(1e-3,sqrt(glmmTMB::VarCorr(F)$cond$g[1]));if(fam=="nb")th=sigma(F)}else be=c(x$b0,1)
 if(anyNA(c(be,sd,th)))return(NULL)
 eta=be[1]+be[2]*X;f=mu(eta);rs=function(v)as.vector(rowsum(v,g))
 b=numeric(G);H=NULL;for(k in 1:80){M=mu(eta+b[g]);sc=switch(fam,pois=y-M,binom=y-M,(y-M)/(1+M/th));inf=switch(fam,pois=M,binom=M*(1-M/K),M*(1+y/th)/(1+M/th)^2);H=rs(inf)+1/sd^2;b=b+pmax(-1,pmin(1,(rs(sc)-b/sd^2)/H))}
 ll=function(b){M=mu(eta+b[g]);rs(switch(fam,pois=dpois(y,M,TRUE),binom=dbinom(y,K,pmin(M/K,1),TRUE),dnbinom(y,mu=M,size=th,log=TRUE)))-b^2/(2*sd^2)}
 z=seq(-6,6,len=61);L=sapply(z,function(k)ll(b+k/sqrt(H)));L=L-apply(L,1,max);cP=t(apply(exp(L),1,cumsum));cP=cP/cP[,61]
 draw=function(){u=runif(G);k=rowSums(cP<u)+1;b+(z[k]+runif(G,-.1,.1))/sqrt(H)}
 A=cbind(y,replicate(S,sim(mu(eta+b[g]),th)));P=cbind(y,replicate(S,sim(mu(eta+draw()[g]),th)));Lp=cbind(y,replicate(S,sim(mu(eta+(b+rnorm(G)/sqrt(H))[g]),th)));U=cbind(y,replicate(S,sim(mu(eta+rnorm(G,0,sd)[g]),th)))
 SS=function(d)colSums(sweep(d,2,colMeans(d))^2);co=switch(fam,pois=c(1,0),binom=c(1,-1/K),c(1,1/th));mm=rowMeans(A);cc=(f+mm)/2;c2=cc+mean(mm-cc);sl=co[1]+2*co[2]*c2
 E=A-cc;d=sweep(E,2,colMeans(E))^2-sl*(A-mm)-co[2]*sweep(A-mm,2,colMeans(A-mm),"*");d=d-rowMeans(d[,-1]);T=colSums(d)
 zz=seq(-8,8,length.out=65);w=dnorm(zz)/sum(dnorm(zz));U8=sapply(zz,function(k)mu(eta+(b+k/sqrt(H))[g]));r2=as.vector(U8^2%*%w)/as.vector(U8%*%w)^2-1;v=pmin(r2*mm^2,co[1]*mm+co[2]*mm^2)
 Tse=colSums((A-mm)^2-(co[1]+2*co[2]*mm)*(A-mm))+c(sum((1+co[2])*v),rep(0,S))
 seO=sqrt(colSums(d^2));seG=sqrt(colSums(rowsum(d,g)^2));infl=function(se)c(T[1]/max(1,se[1]/mean(se[-1])),T[-1])
 pv=function(t){t=signif(t,9);o=t[1];w=t[-1];sign(o-mean(w)+1e-300)*min(1,2*(1+min(sum(w>=o),sum(w<=o)))/(S+1))}
 c(cur=pv(T),se=pv(Tse),inflO=pv(infl(seO)),inflG=pv(infl(seG)),v051=pv(SS(A-f)),mid=pv(SS(A-cc)),drawF=pv(SS(P-f)),drawL=pv(SS(Lp-f)),uncond=pv(SS(U-f)),z=(T[1]-mean(T[-1]))/sd(T[-1]),sdhat=sd,ev=mean(pmin(y,if(fam=="binom")K-y else y)))}
J=expand.grid(i=1:N,j=1:nrow(J0));set.seed(1);J=J[sample(nrow(J)),];cl=parallel::makePSOCKcluster(W);t0=Sys.time()
R=parallel::clusterApplyLB(cl,1:nrow(J),function(k,run,J,J0)tryCatch(run(J$i[k],J0[J$j[k],]),error=function(e)conditionMessage(e)),run,J,J0);parallel::stopCluster(cl);print(Sys.time()-t0)
ok=vapply(R,is.numeric,TRUE);if(any(!ok))print(table(substr(as.character(R[!ok]),1,100)));Z=do.call(rbind,R[ok]);colnames(Z)=sub("\\.y$","",colnames(Z));j=J$j[ok]
p=Z[,c("cur","se","v051","mid","inflG","drawF","uncond")];colnames(p)=c("current","se","v051","midpoint","scaled","drawn","newREs");f=function(v)round(100*tapply(v,factor(j,1:nrow(J0)),mean),1)
out=do.call(rbind,c(lapply(colnames(p),function(t)data.frame(J0,test=t,over=f(p[,t]>0&p[,t]<=.05),under=f(p[,t]<0&p[,t]>=-.05))),list(data.frame(J0,test="greater",over=f(p[,"current"]>0&p[,"current"]<=.1),under=0))))
out$events=f(Z[,"ev"])/100;write.csv(out,"dispersionTests_rare.csv",row.names=FALSE)
