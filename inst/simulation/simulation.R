suppressMessages({library(Matrix);library(parallel)});for (f in list.files("R", full.names = TRUE)) source(f) # run from the package source directory
B<-list(n=160,projects=1,solo_tasks=1,raters=3,regroup=FALSE)
S<-list()
add<-function(id,...){S[[id]]<<-modifyList(B,list(...))}
for(n in c(80,120,160,200,240)){add(paste0("size_1P+S_",n),n=n);add(paste0("size_2PR+S_",n),n=n,projects=2,regroup=TRUE)}
for(n in c(120,160,200))add(paste0("rater2_1P+S_",n),n=n,raters=2)
add("design_1P",solo_tasks=0);add("design_2Pfixed",projects=2,solo_tasks=0);add("design_2PR",projects=2,solo_tasks=0,regroup=TRUE);add("design_2Pfixed+S",projects=2)
for(n in c(120,160))add(paste0("null_1P+S_",n),n=n,lambda=0,sd_influence=0)
add("ord_1P+S",scale=c(1,5));add("ord_2PR+S",projects=2,regroup=TRUE,scale=c(1,5))
add("sort_1P",sorting=.6,solo_tasks=0);add("sort_1P+S",sorting=.6);add("sort_2PR+S",sorting=.6,projects=2,regroup=TRUE)
one<-function(id,r){a<-S[[id]];set.seed(1000*match(id,names(S))+r)
 s<-do.call(ps_sim,a);K<-paste0("K",1:5);P<-paste0("P",1:4)
 f<-suppressWarnings(tryCatch(projspeak(s$ind,s$prod,K,P),error=function(e)NULL)); if(is.null(f))return(data.frame(id=id,rep=r,fail=1))
 # competitor: same mixed model without group influence (rater-adjusted)
 st<-f$par;st[c(3,5)]<-0;st[1:2]<-pmax(st[1:2],.05);d<-f$data;p<-prepare(s$ind,s$prod,K,P,NULL)
 o<-optimise(d,unname(st),list(index=c(3,5),value=c(0,0)));e0<-predict_effects(o$par,d,p)
 x<-max(0,o$objective-f$neg2reml);pv<-.5*pchisq(x,1,lower.tail=FALSE)+.5*pchisq(x,2,lower.tail=FALSE)
 q<-f$persons;th<-s$truth$theta[q$person];th<-th-mean(th)
 mem<-unique(s$ind[!is.na(s$ind$group),1:3]);W<-tapply(s$truth$influence[paste(mem$group,mem$task)],mem$person,mean)[q$person];W<-W-mean(W)
 cc<-function(v){v<-v-mean(v)}
 rm<-function(v)sqrt(mean((cc(v)-th)^2)); sl<-function(v)sum((cc(v)-th)*W)/sum(W^2)
 cbind(data.frame(id=id,rep=r,fail=0,conv=f$converged),t(f$par),setNames(as.data.frame(t(f$par_se)),paste0("se_",par_names)),
 data.frame(p=pv,rmse=rm(q$proficiency),rmse0=rm(e0$prof),rmse_raw=rm(q$raw_all),r=cor(th,q$proficiency),r0=cor(th,e0$prof),r_raw=cor(th,q$raw_all),r_proj=cor(th,q$raw_project),
 cov=mean(abs(q$proficiency-th)<1.96*q$se),cov0=mean(abs(e0$prof-th)<1.96*e0$se),rel=mean(q$reliability),bias_W=sl(q$proficiency),bias_W0=sl(e0$prof),bias_Wraw=sl(q$raw_all)))}
a<-commandArgs(TRUE);R<-as.integer(a[1]);nc<-as.integer(a[2])
J<-expand.grid(id=names(S),r=seq_len(R),stringsAsFactors=FALSE)
if(length(a)>2){J<-J[J$r<=R,];}
tm<-system.time(z<-mclapply(split(seq_len(nrow(J)),(J$r-1)%/%10),function(ix){out<-paste0("simout/b",(J$r[ix[1]]-1)%/%10,".rds");if(file.exists(out))return(0);u<-lapply(ix,function(i)one(J$id[i],J$r[i]));nm<-unique(unlist(lapply(u,names)));saveRDS(do.call(rbind,lapply(u,function(v){v[setdiff(nm,names(v))]<-NA;v[nm]})),out);0},mc.cores=nc,mc.preschedule=FALSE));print(tm)
