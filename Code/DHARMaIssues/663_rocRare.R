# Default dispersion test (#663) for rare Poisson data: power at equal false positive rates, compared with 0.5.1 (variance around the fitted values) and the midpoint test. Results in 663.md
# Rscript 663_rocRare.R <groups> <intercept> <SD of the noise> <first seed> <last seed> <library with DHARMa>; writes roc_*.rds, first half correct, second half overdispersed data;
# per version: value for the ranking (rank among the simulations, ties by the ratio), ratio, two-sided p-value. with "table" as only argument, it prints the table from all files in the working directory
# In 663.md: seeds 1-300 for (300, -3, 0.5), (300, -3, 0.7) and (100, -2, 0.5). R 4.6.2, glmmTMB 1.1.15.2
args=commandArgs(TRUE)
if(identical(args,"table")){ for(k in unique(sub("_[0-9]+[.]rds$","",Sys.glob("roc_*.rds")))){ A=lapply(Sys.glob(paste0(k,"_*.rds")),readRDS);H0=do.call(rbind,lapply(A,function(x)x[1:(nrow(x)/2),]));H1=do.call(rbind,lapply(A,function(x)x[-(1:(nrow(x)/2)),]));cat(k,nrow(H0),"\n")
  for(j in 1:3){s=3*j-2;x=H0[,s];y=H1[,s];flag=function(H)round(100*mean(H[,s+2]<=.05&H[,s+1]>1),1);cat("  ",c("0.5.1","midpoint","final")[j],"AUC",round(mean(outer(y,x,">")+.5*outer(y,x,"==")),3),"power at 5 % false positives",round(100*mean(y>quantile(x,.95))),"flagged: correct",flag(H0),"noise",flag(H1),"\n")} }; quit() }
a=as.numeric(args[1:5]);suppressMessages({library(DHARMa,lib.loc=args[6]);library(glmmTMB)});q=function(e)suppressMessages(suppressWarnings(e));G=a[1];m=5;b0=a[2];noise=a[3];seeds=seq(a[4],a[5])
f=function(i,noise){set.seed(i);g=factor(rep(1:G,each=m));x=runif(G*m,-1,1);y=rpois(G*m,exp(b0+x+rnorm(G,sd=0.7)[g]+rnorm(G*m,sd=noise)));M=q(glmmTMB(y~x+(1|g),data.frame(x,y,g),poisson));r=q(simulateResiduals(M));Y=cbind(r$observedResponse,r$simulatedResponse);F=r$fittedPredictedResponse
 v=function(w)apply(Y-(1-w)*F-w*rowMeans(Y),2,var);z=function(s){s=s/mean(s[-1]);c((rank(s)[1]+rnorm(1)*1e-6-1)/250+ (s[1]-1)*1e-4,s[1],min(1,2*(1+min(sum(s[-1]>=s[1]),sum(s[-1]<=s[1])))/251))}
 n=DHARMa:::getSpread(r);zn=c((rank(n)[1]-1)/250+(n[1]-1)*1e-4,n[1],min(1,2*(1+min(sum(n[-1]>=n[1]),sum(n[-1]<=n[1])))/251));c(z(v(0)),z(v(.5)),zn)}
o=rbind(t(sapply(seeds,f,noise=0)),t(sapply(seeds+1e4,f,noise=noise)));saveRDS(o,sprintf("roc_%g_%g_%g_%g.rds",a[1],a[2],a[3],a[4]))
