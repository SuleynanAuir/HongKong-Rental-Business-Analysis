if(.Platform$OS.type=="windows")invisible(try(Sys.setlocale("LC_CTYPE","English_United States.utf8"),silent=TRUE))
options(stringsAsFactors=FALSE)
args<-commandArgs(FALSE);home<-dirname(normalizePath(sub("^--file=","",args[grepl("^--file=",args)])[1],winslash="/"));out<-file.path(home,"outputs")
readchars<-function(p)read.csv(p,colClasses="character",fileEncoding="UTF-8-BOM",na.strings=c("","NA"),check.names=FALSE)
p<-readchars(file.path(out,"LLM_predictions.csv"));for(v in c("actual","predicted","seed","has_text"))p[[v]]<-as.numeric(p[[v]])
m<-read.csv(file.path(out,"LLM_metrics_by_seed.csv"));s<-read.csv(file.path(out,"LLM_metrics_summary.csv"))
checks<-list();addcheck<-function(name,ok)checks[[length(checks)+1]]<<-data.frame(check=name,passed=isTRUE(ok))
addcheck("Complete 30 fixed-forest fits",nrow(unique(p[c("scope","arm","seed")]))==30)
for(i in seq_len(nrow(m))){a<-p[p$scope==m$scope[i]&p$arm==m$arm[i]&p$seed==m$seed[i],]
 if(m$group[i]=="With_text")a<-a[a$has_text==1,];if(m$group[i]=="Without_text")a<-a[a$has_text==0,]
 v<-c(n=nrow(a),MAE=mean(abs(a$actual-a$predicted)),RMSE=sqrt(mean((a$actual-a$predicted)^2)),R2=1-sum((a$actual-a$predicted)^2)/sum((a$actual-mean(a$actual))^2))
 addcheck(paste("Metrics",i),max(abs(v-unlist(m[i,names(v)])))<1e-8)
}
# Paired host-cluster bootstrap of seed-mean losses (same estimand as the main table).
set.seed(20261117);cis<-list()
for(scope in unique(p$scope)){
 z<-p[p$scope==scope,];ids<-unique(z$listing_id)
 for(reference in c("Structured","Coverage"))for(arm in setdiff(unique(z$arm),reference)){
  if(reference=="Coverage"&&arm=="Structured")next
  loss<-function(model){a<-z[z$arm==model,];byid<-split(a,a$listing_id);do.call(rbind,lapply(ids,function(id){b<-byid[[id]];b<-b[order(b$seed),];data.frame(listing_id=id,host_id=b$host_id[1],ae=mean(abs(b$actual-b$predicted)),se1=(b$actual[1]-b$predicted[1])^2,se2=(b$actual[2]-b$predicted[2])^2,se3=(b$actual[3]-b$predicted[3])^2)}))}
  a<-loss(arm);b<-loss(reference);stopifnot(identical(a$listing_id,b$listing_id));err<-data.frame(host_id=a$host_id,n=1,dae=a$ae-b$ae,a1=a$se1,a2=a$se2,a3=a$se3,b1=b$se1,b2=b$se2,b3=b$se3)
  hs<-aggregate(.~host_id,err,sum);H<-nrow(hs);v<-as.matrix(hs[-1]);tot<-colSums(v)
  delta<-function(w)c(MAE=w['dae']/w['n'],RMSE=mean(sqrt(w[c('a1','a2','a3')]/w['n']))-mean(sqrt(w[c('b1','b2','b3')]/w['n'])))
  point<-delta(tot);boots<-replicate(2000,delta(colSums(v[sample.int(H,H,replace=TRUE),,drop=FALSE])))
  cis[[length(cis)+1]]<-data.frame(scope=scope,arm=arm,reference=reference,MAE_difference=unname(point[1]),MAE_lower=quantile(boots[1,],.025),MAE_upper=quantile(boots[1,],.975),RMSE_difference=unname(point[2]),RMSE_lower=quantile(boots[2,],.025),RMSE_upper=quantile(boots[2,],.975))
 }
 # Same test IDs, targets and hosts in every arm and seed.
 ref<-z[z$arm=="Structured"&z$seed==min(z$seed),c("listing_id","host_id","actual")]
 for(g in split(z,list(z$arm,z$seed),drop=TRUE))addcheck(paste("Identical evaluation records",scope,g$arm[1],g$seed[1]),identical(g[c("listing_id","host_id","actual")],ref)||isTRUE(all.equal(g[c("listing_id","host_id","actual")],ref,check.attributes=FALSE)))
}
ci<-do.call(rbind,cis);write.csv(ci,file.path(out,"LLM_paired_host_bootstrap.csv"),row.names=FALSE)
inp<-readRDS(file.path(out,"LLM_input.rds"));lab<-read.csv(file.path(out,"LLM_review_labels.csv"));f<-readchars(file.path(out,"LLM_listing_features.csv"))
addcheck("Full sampled-review label coverage",nrow(lab)==nrow(inp$reviews)&&setequal(lab$opaque_id,inp$reviews$opaque_id)&&!anyDuplicated(lab$opaque_id))
addcheck("Only defined label codes",all(as.matrix(lab[-1])%in%c(-1,0,1,2,9)))
addcheck("One feature row per original listing",nrow(f)==5123&&!anyDuplicated(f$listing_id)&&setequal(f$listing_id,inp$listing_ids))
for(v in grep("^(overall_|aspect_)",names(f),value=TRUE)){q<-as.numeric(f[[v]]);lo<-if(grepl("_net$",v))-1 else 0;addcheck(paste("Valid feature range",v),all(is.na(q)|(q>=lo&q<=1)))}
addcheck("Unreviewed sentiment stays missing",all(is.na(f$overall_positive[f$llm_has_text=="0"])))
base_old<-read.csv(file.path(home,"data/RF_reference_metrics.csv"))
old<-base_old[base_old$arm=="Structured"&base_old$group=="All",];new<-m[m$arm=="Structured"&m$group=="All",]
ix<-match(paste(new$scope,new$seed),paste(old$scope,old$seed));addcheck("Same-environment structural baseline reproduced",max(abs(as.matrix(new[c("MAE","RMSE","R2")])-as.matrix(old[ix,c("MAE","RMSE","R2")])))<1e-8)
forms<-read.csv(file.path(out,"LLM_model_formulas.csv"));addcheck("Target aliases and identifiers excluded from predictors",!any(grepl("quote_total_hkd|listing_id|host_id|reviewer|estimated_revenue",forms$formula)))
checks<-do.call(rbind,checks);write.csv(checks,file.path(out,"LLM_verification.csv"),row.names=FALSE)
stopifnot(all(checks$passed))
fig<-file.path(out,"figures");dir.create(fig,showWarnings=FALSE)
arms<-c("Structured","Coverage","Overall","Aspects","Overall_Aspects");labels<-c("Structured baseline","+ Text coverage","+ Overall sentiment","+ Aspect sentiment","+ Both types")
png(file.path(fig,"LLM_MAE_comparison.png"),width=2100,height=1100,res=180)
par(mfrow=c(1,2),mar=c(5,10,4,2),las=1)
for(scope in c("Peer_row_split","Host_group_split")){a<-s[s$scope==scope&s$group=="All",];a<-a[match(arms,a$arm),];yy<-5:1
 plot(a$MAE,yy,pch=19,cex=1.2,col="#23566C",xlim=range(c(a$MAE_seed_min,a$MAE_seed_max))*c(.97,1.03),ylim=c(.5,5.5),yaxt="n",ylab="",xlab="Holdout MAE (HKD per night; lower is better)",main=if(scope=="Peer_row_split")"Existing listing split"else"Host-grouped split")
 axis(2,at=yy,labels=labels,tick=FALSE,cex.axis=.8);segments(a$MAE_seed_min,yy,a$MAE_seed_max,yy,lwd=2,col="#23566C");abline(v=a$MAE[1],lty=3,col="#AF674A")
 mtext("Points: three-seed mean; bars: seed range, not confidence intervals",side=1,line=3.5,cex=.65)
};dev.off()
cat("Verification:",nrow(checks),"checks passed.\n");print(s[s$group=="All",],row.names=FALSE);print(ci[ci$reference=="Coverage",],row.names=FALSE)
