# ROC comparison (#663) of the default dispersion test of DHARMa 0.6.0 with the test of 0.5.1 and with partialRefit, in the GLMM design of Leite et al. (2025): lme4, 100 groups with 2 or 10 observations, RE variance 1
# Run: MACJOB_CORES=16 Rscript 663_rocLeite.R <data sets per cell>, in a folder with a library lib/ that contains DHARMa 0.6.0; not on Windows (mclapply); writes res.rds
# DHARMa 0.6.0 (038eda7), lme4 2.1.0, R 4.6.2, macOS; seeds 100001 onwards; results in 663.md for 300 data sets per cell (25 minutes with 16 workers)

.libPaths(c(file.path(getwd(),"lib"),.libPaths()))
args=commandArgs(TRUE); nRep=as.integer(args[1]); nc=as.integer(Sys.getenv("MACJOB_CORES","4"))
library(DHARMa); library(lme4); library(parallel)
grid=expand.grid(rep=seq_len(nRep),od=c(0,.3),n=c(200,1000),int=c(-1.5,0,1.5),fam=c("pois","bin"),stringsAsFactors=FALSE)
grid$m=100
if(length(args)>1) grid=grid[grid$rep<=nRep & grid$n==as.integer(args[2]),]
one=function(j){ g=grid[j,]; set.seed(1e5+j)
 tryCatch(suppressMessages(suppressWarnings({
 f=if(g$fam=="pois") poisson() else binomial()
 d=createData(sampleSize=g$n,intercept=g$int,numGroups=g$m,overdispersion=g$od,randomEffectVariance=1,family=f,binomialTrials=if(g$fam=="bin") 10 else 1)
 fit=if(g$fam=="pois") glmer(observedResponse~Environment1+(1|group),d,family=poisson()) else glmer(cbind(observedResponse1,observedResponse0)~Environment1+(1|group),d,family=binomial())
 tm=function(e) system.time(e)[[3]]
 t1=tm({r=simulateResiduals(fit); a=testDispersion(r,plot=FALSE)})
 # default before 0.6.0: spread around the fitted values without random effects
 obs=var(r$observedResponse-r$fittedPredictedResponse); s=apply(r$simulatedResponse-r$fittedPredictedResponse,2,var)
 pold=min(1,2*min(mean(s>=obs),mean(s<=obs)))
 t2=tm(b<-testDispersion(r,plot=FALSE,type="partialRefit"))
 t3=NA; cc=list(p.value=NA,statistic=NA)

 c(j=j,pOld=pold,sOld=obs/mean(s),pNew=a$p.value,sNew=unname(a$statistic),pPart=b$p.value,sPart=unname(b$statistic),pRef=cc$p.value,sRef=unname(cc$statistic),tNew=t1,tPart=t2,tRef=t3)
 })),error=function(e) {message(j,": ",conditionMessage(e)); c(j=j,rep(NA,11))})}
idx=sample(nrow(grid)); t0=Sys.time()
res=do.call(rbind,mclapply(idx,one,mc.cores=nc,mc.preschedule=FALSE))
res=cbind(grid[res[,"j"],],as.data.frame(res)); saveRDS(res,"res.rds"); print(Sys.time()-t0); print(sessionInfo())

# ROC: evidence for overdispersion is the one-sided p-value; AUC, power at 5 % false positives, and rejections of the two-sided test at 0.05
r = readRDS("res.rds"); sc = function(p, s) ifelse(s > 1, 1 - p / 2, p / 2) # one-sided evidence for overdispersion
auc = function(a, b) mean(outer(b, a, function(x, y) (x > y) + .5 * (x == y)))
tpr = function(a, b, al) { h = sort(unique(c(a, -Inf, Inf)), decreasing = TRUE); f = sapply(h, function(t) mean(a >= t)); w = sapply(h, function(t) mean(b >= t)); 100 * approx(f, w, al, ties = max)$y }
for(k in split(r, list(r$fam, r$n, r$int), drop = TRUE)) { o = c()
  for(t in c("Old", "New", "Part")) { x = sc(k[[paste0("p", t)]], k[[paste0("s", t)]]); a = na.omit(x[k$od == 0]); b = na.omit(x[k$od > 0]); o = c(o, sprintf("%s AUC %.2f, TPR@5%% %3.0f, raw %3.0f/%3.0f", t, auc(a, b), tpr(a, b, .05), 100 * mean(a > .975), 100 * mean(b > .975))) }
  cat(sprintf("%-4s n %4d int %4.1f |", k$fam[1], as.integer(k$n[1]), k$int[1]), paste(o, collapse = " | "), "\n") }

# bootstrap intervals for the difference in AUC

auc = function(a, b) { x = rank(c(b, a)); (sum(x[seq_along(b)]) - length(b) * (length(b) + 1) / 2) / length(a) / length(b) }
set.seed(1); D = c(); V = c()
for(k in split(r, list(r$fam, r$n, r$int), drop = TRUE)) { O = sc(k$pOld, k$sOld); N = sc(k$pNew, k$sNew); i0 = which(k$od == 0); i1 = which(k$od > 0)
  f = function(a, b) auc(N[a], N[b]) - auc(O[a], O[b]); b = replicate(1000, f(sample(i0, replace = TRUE), sample(i1, replace = TRUE))); D = c(D, f(i0, i1)); V = c(V, var(b))
  cat(sprintf("%-4s n %4d int %4.1f: AUC new - old %+.3f (95%% %+.3f to %+.3f)\n", k$fam[1], as.integer(k$n[1]), k$int[1], f(i0, i1), quantile(b, .025), quantile(b, .975))) }
cat(sprintf("mean difference %+.3f, SE %.3f\n", mean(D), sqrt(sum(V)) / length(V)))
