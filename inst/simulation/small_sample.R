suppressMessages(library(Matrix)); for (f in list.files("R", full.names = TRUE)) source(f) # run from the package source directory
K<-paste0("K",1:5);P<-paste0("P",1:4)
one<-function(r,n,solo,raters){set.seed(9e5+r)
 s<-ps_sim(n=n,projects=1,solo_tasks=solo,raters=raters,regroup=FALSE,scale=c(1,5))
 B<-as.integer(sub("s","",s$ind$person))>n/2; s$ind$school<-ifelse(B,"B","A")
 gB<-as.integer(sub("g","",s$prod$group))>n/8
 s$ind$rater<-paste0(s$ind$rater,s$ind$school); s$prod$rater<-paste0(s$prod$rater,ifelse(gB,"B","A"))
 f<-suppressWarnings(tryCatch(projspeak(s$ind,s$prod,K,P,school="school"),error=function(e)NULL)); if(is.null(f))return(NULL)
 x<-suppressWarnings(tryCatch(ps_test(f)$p,error=function(e)NA)); q<-f$persons; th<-s$truth$theta[q$person]
 w<-function(v)v-ave(v,q$school)   # within school only: schools are not linked
 c(lambda=f$par[["lambda"]],sel=f$par_se[["lambda"]],sdth=f$par[["sd_theta"]],p=x,r=cor(w(th),w(q$proficiency)),rraw=cor(w(th),w(q$raw_all)),rmse=sqrt(mean((w(th)-w(q$proficiency))^2)),rmseraw=sqrt(mean((w(th)-w(q$raw_all))^2)),edge=abs(f$par[["lambda"]])>3)}
a<-commandArgs(TRUE);z<-lapply(1:200,one,n=as.integer(a[1]),solo=as.integer(a[2]),raters=as.integer(a[3]))
z<-as.data.frame(do.call(rbind,z));saveRDS(z,sprintf("small_%s_%s_%s.rds",a[1],a[2],a[3]))
cat(a,"fits",nrow(z),"lambda median",median(z$lambda),"IQR",quantile(z$lambda,c(.05,.95)),"edge",mean(z$edge),"seNA",mean(is.na(z$sel)),"power",mean(z$p<.05,na.rm=TRUE),"sdth",mean(z$sdth),"r",mean(z$r,na.rm=TRUE),"rraw",mean(z$rraw),"rmse",mean(z$rmse),mean(z$rmseraw),"\n")
