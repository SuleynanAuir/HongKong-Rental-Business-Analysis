# Independent metric/identity/ensemble verification and paired fixed-fit uncertainty.
if(.Platform$OS.type=="windows")invisible(try(Sys.setlocale("LC_CTYPE","English_United States.utf8"),silent=TRUE))
options(stringsAsFactors=FALSE)
args<-commandArgs(FALSE);home<-dirname(normalizePath(sub("^--file=","",args[grepl("^--file=",args)])[1],winslash="/"));ds<-dirname(home);out<-file.path(home,"outputs")
readchars<-function(p)read.csv(p,colClasses="character",fileEncoding="UTF-8-BOM",na.strings=c("","NA"),check.names=FALSE)
p<-readchars(file.path(out,"multimodel_predictions.csv"));for(v in c("actual","predicted","seed","has_text"))p[[v]]<-as.numeric(p[[v]])
m<-read.csv(file.path(out,"multimodel_metrics_by_fit.csv"));s<-read.csv(file.path(out,"multimodel_summary.csv"))
arms<-c("Structured","Coverage","Overall","Aspects","Overall_Aspects");models<-c("Linear","Tree","RF","XGBoost","ExtraTrees","SVR","NN","Blend")
checks<-list();check<-function(name,ok)checks[[length(checks)+1]]<<-data.frame(check=name,passed=isTRUE(ok))
check("All 80 scope/model/feature combinations",nrow(unique(p[c("scope","model","arm")]))==80)
check("Expected 180 prediction fits",nrow(unique(p[c("scope","model","arm","seed")]))==180)
for(i in seq_len(nrow(m))){a<-p[p$scope==m$scope[i]&p$model==m$model[i]&p$arm==m$arm[i]&p$seed==m$seed[i],]
 if(m$group[i]=="With_text")a<-a[a$has_text==1,];if(m$group[i]=="Without_text")a<-a[a$has_text==0,]
 y<-a$actual;pr<-a$predicted;v<-c(n=nrow(a),MAE=mean(abs(y-pr)),RMSE=sqrt(mean((y-pr)^2)),R2=1-sum((y-pr)^2)/sum((y-mean(y))^2))
 check(paste("Metrics",i),max(abs(v-unlist(m[i,names(v)])))<1e-8)
}
for(i in seq_len(nrow(s))){a<-m[m$scope==s$scope[i]&m$model==s$model[i]&m$arm==s$arm[i]&m$group==s$group[i],]
 check(paste("Mean summary",i),max(abs(colMeans(a[c("MAE","RMSE","R2")])-unlist(s[i,c("MAE","RMSE","R2")])))<1e-8)}
ci<-list();set.seed(20261117)
for(scope in unique(p$scope)){
 z<-p[p$scope==scope,];ref<-z[z$model=="Linear"&z$arm=="Structured",];ids<-ref$listing_id;hosts<-unique(ref$host_id);H<-length(hosts)
 for(a in split(z,list(z$model,z$arm,z$seed),drop=TRUE)){
  ix<-match(ids,a$listing_id)
  check(paste("Same holdout",scope,a$model[1],a$arm[1],a$seed[1]),nrow(a)==nrow(ref)&&!anyNA(ix)&&identical(a$host_id[ix],ref$host_id)&&max(abs(a$actual[ix]-ref$actual))<1e-8)
 }
 # One resampling plan shared by all paired comparisons in a scope.
 W<-vapply(seq_len(2000),function(i)tabulate(sample.int(H,H,replace=TRUE),nbins=H),integer(H))
 host_index<-match(ref$host_id,hosts)
 for(model in models){
  loss<-function(arm){a<-z[z$model==model&z$arm==arm,];ss<-sort(unique(a$seed));pr<-sapply(ss,function(seed){b<-a[a$seed==seed,];b$predicted[match(ids,b$listing_id)]});if(is.null(dim(pr)))pr<-matrix(pr,ncol=1)
   e<-pr-ref$actual;list(ae=rowMeans(abs(e)),se=e^2,seeds=ss)
  }
  losses<-setNames(lapply(arms,loss),arms)
  for(reference in c("Structured","Coverage"))for(arm in setdiff(arms,reference)){
   if(reference=="Coverage"&&arm=="Structured")next
   a<-losses[[arm]];b<-losses[[reference]];stopifnot(identical(a$seeds,b$seeds));k<-ncol(a$se)
   mat<-cbind(n=1,dae=a$ae-b$ae,a$se,b$se);hs<-rowsum(mat,host_index,reorder=FALSE)
   totals<-colSums(hs);boots<-t(W)%*%hs
   delta<-function(t){c(MAE=t[2]/t[1],RMSE=mean(sqrt(t[2+seq_len(k)]/t[1]))-mean(sqrt(t[2+k+seq_len(k)]/t[1])))}
   point<-delta(totals);mae<-boots[,2]/boots[,1];rmse<-rowMeans(sqrt(boots[,2+seq_len(k),drop=FALSE]/boots[,1]))-rowMeans(sqrt(boots[,2+k+seq_len(k),drop=FALSE]/boots[,1]))
   ci[[length(ci)+1]]<-data.frame(scope=scope,model=model,arm=arm,reference=reference,MAE_difference=unname(point[1]),MAE_lower=quantile(mae,.025),MAE_upper=quantile(mae,.975),RMSE_difference=unname(point[2]),RMSE_lower=quantile(rmse,.025),RMSE_upper=quantile(rmse,.975))
  }
 }
 for(arm in arms)for(seed in 20261116:20261118){
  pull<-function(model){a<-z[z$model==model&z$arm==arm&z$seed==seed,];a$predicted[match(ids,a$listing_id)]}
  check(paste("Fixed blend",scope,arm,seed),max(abs(pull("Blend")-(.1*pull("RF")+.7*pull("XGBoost")+.2*pull("ExtraTrees"))))<1e-8)
 }
}
ci<-do.call(rbind,ci);write.csv(ci,file.path(out,"multimodel_paired_host_bootstrap.csv"),row.names=FALSE)
base<-s[s$group=="All",];wide<-do.call(rbind,lapply(split(base,list(base$scope,base$model),drop=TRUE),function(a){a<-a[match(arms,a$arm),];r<-data.frame(scope=a$scope[1],model=a$model[1]);for(i in seq_along(arms))for(metric in c("MAE","RMSE","R2"))r[[paste(arms[i],metric,sep="_")]]<-a[[metric]][i];r}))
write.csv(wide,file.path(out,"multimodel_wide.csv"),row.names=FALSE)
old<-read.csv(file.path(ds,"outputs/LLM_metrics_by_seed.csv"));r<-m[m$model=="RF",];ix<-match(paste(r$scope,r$arm,r$seed,r$group),paste(old$scope,old$arm,old$seed,old$group))
check("RF exactly reuses previous same-run results",!anyNA(ix)&&max(abs(as.matrix(r[c("MAE","RMSE","R2")])-as.matrix(old[ix,c("MAE","RMSE","R2")])))<1e-8)
splitinfo<-read.csv(file.path(out,"multimodel_splits.csv"));check("Host-grouped evaluation has no overlapping host",splitinfo$overlap_hosts[splitinfo$scope=="Host_group_split"]==0)
forms<-read.csv(file.path(out,"multimodel_formulas.csv"));check("No identifiers or target aliases in predictors",!any(grepl("quote_total_hkd|listing_id|host_id|estimated_revenue|reviewer",forms$linear_formula)))
diag<-read.csv(file.path(out,"multimodel_fit_diagnostics.csv"));write.csv(diag[diag$model=="NN",],file.path(out,"NN_convergence.csv"),row.names=FALSE)
checks<-do.call(rbind,checks);write.csv(checks,file.path(out,"multimodel_verification.csv"),row.names=FALSE);stopifnot(all(checks$passed))
fig<-file.path(out,"figures");dir.create(fig,showWarnings=FALSE)
png(file.path(fig,"cross_model_MAE_change.png"),width=2300,height=1350,res=180)
par(mfrow=c(1,2),mar=c(5,8,4,2),las=1)
cols<-c(Overall="#245B75",Aspects="#B16A43",Overall_Aspects="#65886B")
for(scope in unique(p$scope)){
 a<-ci[ci$scope==scope&ci$reference=="Structured"&ci$arm%in%names(cols),];xx<-range(c(a$MAE_lower,a$MAE_upper,0));xx<-xx+c(-1,1)*diff(xx)*.04
 plot(0,0,type="n",xlim=xx,ylim=c(.5,8.5),yaxt="n",ylab="",xlab="MAE change vs structured (HKD/night; negative is better)",main=if(scope=="Peer_row_split")"Existing listing split"else"Host-grouped split")
 axis(2,at=8:1,labels=models,tick=FALSE);abline(v=0,lty=3,col="#777777")
 for(j in seq_along(cols)){arm<-names(cols)[j];b<-a[a$arm==arm,];b<-b[match(models,b$model),];yy<-8:1+(j-2)*.17;segments(b$MAE_lower,yy,b$MAE_upper,yy,col=cols[j],lwd=2);points(b$MAE_difference,yy,pch=19,col=cols[j],cex=.7)}
 legend("bottomright",legend=c("Overall sentiment","Aspect sentiment","Both"),pch=19,col=cols,bty="n",cex=.75)
 mtext("Bars: paired host-cluster 95% intervals, fixed fits; exploratory",side=1,line=3.7,cex=.65)
};dev.off()
cat(nrow(checks),"verification checks passed.\n");print(wide[wide$scope=="Peer_row_split",c("model","Structured_MAE","Overall_MAE","Aspects_MAE","Overall_Aspects_MAE")],row.names=FALSE)
cat("NEURAL NETWORKS AT ITERATION LIMIT:",sum(diag$NN_convergence_1==1,na.rm=TRUE)+sum(diag$NN_convergence_2==1,na.rm=TRUE),"/",2*sum(diag$model=="NN"),"\n")
