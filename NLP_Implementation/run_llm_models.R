# Frozen R-only incremental experiment. No test-led tuning or serialized peer model loading.
if(.Platform$OS.type=="windows")invisible(try(Sys.setlocale("LC_CTYPE","English_United States.utf8"),silent=TRUE))
options(stringsAsFactors=FALSE,warn=1)
args<-commandArgs(FALSE);home<-dirname(normalizePath(sub("^--file=","",args[grepl("^--file=",args)])[1],winslash="/"));ef<-dirname(home)
.libPaths(c(file.path(home,"r_lib"),.libPaths()))
stopifnot(requireNamespace("ranger",quietly=TRUE))
out<-file.path(home,"outputs");save_csv<-function(x,n)write.csv(x,file.path(out,n),row.names=FALSE,na="",fileEncoding="UTF-8")
readchars<-function(p)read.csv(p,colClasses="character",fileEncoding="UTF-8-BOM",na.strings=c("","NA"),check.names=FALSE)
src<-file.path(home,"data/source_project")
d<-readchars(file.path(src,"Cleaned_data/clean_listings.csv"));s<-readchars(file.path(src,"ML_price_outputs/split.csv"));nlp<-readchars(file.path(out,"LLM_listing_features.csv"))
stopifnot(nrow(d)==5123,!anyDuplicated(nlp$listing_id),setequal(d$listing_id,nlp$listing_id))
nums<-c("accommodates","bedrooms","beds","bathrooms","minimum_nights","number_of_reviews","review_scores_rating","is_superhost","has_wifi","has_air_conditioning","has_kitchen","has_washer","has_elevator","has_workspace","has_self_checkin","quote_nights","quote_lead_days","latitude","longitude","host_listing_count","number_of_reviews_ltm")
cats<-c("district","room_type","quote_checkin_month","property_type","bathroom_type")
for(v in c("price_hkd",nums))d[[v]]<-as.numeric(d[[v]])
d$peer_split<-s$split[match(d$listing_id,s$listing_id)];newvars<-setdiff(names(nlp),"listing_id")
for(v in newvars)d[[v]]<-as.numeric(nlp[[v]][match(d$listing_id,nlp$listing_id)])
controls<-grep("^llm_",newvars,value=TRUE);sent<-grep("^overall_",newvars,value=TRUE);aspects<-grep("^aspect_",newvars,value=TRUE)
arms<-list(Structured=character(),Coverage=controls,Overall=c(controls,sent),Aspects=c(controls,aspects),Overall_Aspects=c(controls,sent,aspects))
prepare<-function(a,b){
 for(v in c(nums,newvars)){med<-median(a[[v]][is.finite(a[[v]])],na.rm=TRUE);if(!is.finite(med))med<-0
  for(w in c("a","b")){z<-get(w);miss<-!is.finite(z[[v]]);if(v%in%nums)z[[paste0(v,"_NA")]]<-as.integer(miss);z[[v]][miss]<-med;assign(w,z)}}
 for(v in cats){q<-a[[v]];q[is.na(q)]<-"Unknown";tb<-sort(table(q),decreasing=TRUE);keep<-names(tb)[tb>=20];ref<-names(tb)[1]
  for(w in c("a","b")){z<-get(w);q<-z[[v]];q[is.na(q)]<-"Unknown";q[!q%in%keep]<-ref;z[[v]]<-factor(q,levels=unique(c(ref,keep)));assign(w,z)}}
 list(tr=a,te=b)
}
temp<-prepare(d[d$peer_split=="train",],d[d$peer_split=="train",])$tr;basevars<-c(nums,cats,paste0(nums,"_NA"));basevars<-basevars[vapply(temp[basevars],function(v)length(unique(v))>1,logical(1))]
hf<-readchars(file.path(home,"data/host_split.csv"));hf$fold<-as.integer(hf$fold)
hashfold<-function(id)1L+(sum(utf8ToInt(id)*seq_along(utf8ToInt(id)))%%5L)
hostmap<-data.frame(host_id=unique(d$host_id));hostmap$fold<-hf$fold[match(hostmap$host_id,hf$host_id)]
missing<-is.na(hostmap$fold);hostmap$fold[missing]<-vapply(hostmap$host_id[missing],hashfold,integer(1));d$host_fold<-hostmap$fold[match(d$host_id,hostmap$host_id)]
save_csv(d[c("listing_id","host_id","peer_split","host_fold","llm_has_text")],"LLM_listing_assignment.csv")
score<-function(y,p,h)c(n=length(y),MAE=mean(abs(y-p)),RMSE=sqrt(mean((y-p)^2)),R2=1-sum((y-p)^2)/sum((y-mean(y))^2),host_macro_MAE=mean(tapply(abs(y-p),h,mean)))
preds<-list();metrics<-list();sizes<-list();forms<-list();seeds<-20261116:20261118
for(scope in c("Peer_row_split","Host_group_split")){
 if(scope=="Peer_row_split"){tr<-rbind(d[d$peer_split=="train",],d[d$peer_split=="validation",]);te<-d[d$peer_split=="test",]}else{tr<-d[d$host_fold!=1,];te<-d[d$host_fold==1,]}
 overlap<-length(intersect(tr$host_id,te$host_id));if(scope=="Host_group_split")stopifnot(overlap==0)
 sizes[[scope]]<-data.frame(scope=scope,development=nrow(tr),holdout=nrow(te),development_hosts=length(unique(tr$host_id)),holdout_hosts=length(unique(te$host_id)),overlap_hosts=overlap,holdout_with_text=sum(te$llm_has_text==1))
 p<-prepare(tr,te);tr<-p$tr;te<-p$te
 for(arm in names(arms))for(seed in seeds){
  vars<-c(basevars,arms[[arm]]);vars<-vars[vapply(tr[vars],function(v)length(unique(v))>1,logical(1))];f<-reformulate(vars,response="price_hkd")
  cat(scope,arm,"seed",seed,"predictors",length(vars),"\n");flush.console()
  fit<-ranger::ranger(f,data=tr,num.trees=800,mtry=16,min.node.size=2,sample.fraction=1,respect.unordered.factors="order",seed=seed,num.threads=2)
  pr<-as.numeric(predict(fit,data=te)$predictions);stopifnot(all(is.finite(pr)))
  a<-data.frame(scope=scope,arm=arm,seed=seed,listing_id=te$listing_id,host_id=te$host_id,room_type=as.character(te$room_type),has_text=te$llm_has_text,actual=te$price_hkd,predicted=pr)
  preds[[length(preds)+1]]<-a
  groups<-list(All=rep(TRUE,nrow(te)),With_text=te$llm_has_text==1,Without_text=te$llm_has_text==0)
  for(g in names(groups)){ix<-groups[[g]];metrics[[length(metrics)+1]]<-data.frame(scope=scope,arm=arm,seed=seed,group=g,as.list(score(te$price_hkd[ix],pr[ix],te$host_id[ix])))}
  if(seed==seeds[1])forms[[length(forms)+1]]<-data.frame(scope=scope,arm=arm,predictors=length(vars),formula=paste(deparse(f),collapse=" "))
  save_csv(do.call(rbind,preds),"LLM_predictions.csv");save_csv(do.call(rbind,metrics),"LLM_metrics_by_seed.csv")
 }
}
save_csv(do.call(rbind,sizes),"LLM_split_summary.csv");save_csv(do.call(rbind,forms),"LLM_model_formulas.csv")
m<-do.call(rbind,metrics);summary<-do.call(rbind,lapply(split(m,list(m$scope,m$arm,m$group),drop=TRUE),function(a)data.frame(scope=a$scope[1],arm=a$arm[1],group=a$group[1],n=a$n[1],MAE=mean(a$MAE),RMSE=mean(a$RMSE),R2=mean(a$R2),MAE_seed_min=min(a$MAE),MAE_seed_max=max(a$MAE))))
save_csv(summary,"LLM_metrics_summary.csv")
capture.output(sessionInfo(),file=file.path(out,"LLM_R_sessionInfo.txt"));print(summary[summary$group=="All",],row.names=FALSE)
