# R-only cross-family extension. Fixed original settings; no new API or test-led tuning.
if(.Platform$OS.type=="windows")invisible(try(Sys.setlocale("LC_CTYPE","English_United States.utf8"),silent=TRUE))
options(stringsAsFactors=FALSE,warn=1)
args<-commandArgs(FALSE);home<-dirname(normalizePath(sub("^--file=","",args[grepl("^--file=",args)])[1],winslash="/"));ds<-dirname(home);ef<-dirname(ds)
.libPaths(c(file.path(ds,"r_lib"),.libPaths()))
stopifnot(all(vapply(c("rpart","ranger","xgboost","e1071","nnet"),requireNamespace,logical(1),quietly=TRUE)))
out<-Sys.getenv("NLP_MM_OUT",file.path(home,"outputs"));cache<-file.path(out,"fit_cache");dir.create(cache,recursive=TRUE,showWarnings=FALSE)
mode<-commandArgs(TRUE);if(!length(mode))mode<-"all"
readchars<-function(p)read.csv(p,colClasses="character",fileEncoding="UTF-8-BOM",na.strings=c("","NA"),check.names=FALSE)
savecsv<-function(x,n)write.csv(x,file.path(out,n),row.names=FALSE,na="",fileEncoding="UTF-8")
src<-file.path(ds,"data/source_project")
source(file.path(home,"provenance.R"),local=TRUE)
d<-readchars(file.path(src,"Cleaned_data/clean_listings.csv"));s<-readchars(file.path(src,"ML_price_outputs/split.csv"))
nlp<-readchars(file.path(ds,"outputs/LLM_listing_features.csv"));assignment<-readchars(file.path(ds,"outputs/LLM_listing_assignment.csv"))
stopifnot(nrow(d)==5123,!anyDuplicated(nlp$listing_id),setequal(d$listing_id,nlp$listing_id))
nums<-c("accommodates","bedrooms","beds","bathrooms","minimum_nights","number_of_reviews","review_scores_rating","is_superhost","has_wifi","has_air_conditioning","has_kitchen","has_washer","has_elevator","has_workspace","has_self_checkin","quote_nights","quote_lead_days","latitude","longitude","host_listing_count","number_of_reviews_ltm")
cats<-c("district","room_type","quote_checkin_month","property_type","bathroom_type")
for(v in c("price_hkd",nums))d[[v]]<-as.numeric(d[[v]])
newvars<-setdiff(names(nlp),"listing_id");for(v in newvars)d[[v]]<-as.numeric(nlp[[v]][match(d$listing_id,nlp$listing_id)])
d$peer_split<-s$split[match(d$listing_id,s$listing_id)];d$host_fold<-as.integer(assignment$host_fold[match(d$listing_id,assignment$listing_id)])
controls<-grep("^llm_",newvars,value=TRUE);sent<-grep("^overall_",newvars,value=TRUE);aspects<-grep("^aspect_",newvars,value=TRUE)
arms<-list(Structured=character(),Coverage=controls,Overall=c(controls,sent),Aspects=c(controls,aspects),Overall_Aspects=c(controls,sent,aspects))
prepare<-function(a,b){
 for(v in c(nums,newvars)){med<-median(a[[v]][is.finite(a[[v]])],na.rm=TRUE);if(!is.finite(med))med<-0
  for(w in c("a","b")){z<-get(w);miss<-!is.finite(z[[v]]);if(v%in%nums)z[[paste0(v,"_NA")]]<-as.integer(miss);z[[v]][miss]<-med;assign(w,z)}}
 for(v in cats){q<-a[[v]];q[is.na(q)]<-"Unknown";tb<-sort(table(q),decreasing=TRUE);keep<-names(tb)[tb>=20];ref<-names(tb)[1]
  for(w in c("a","b")){z<-get(w);q<-z[[v]];q[is.na(q)]<-"Unknown";q[!q%in%keep]<-ref;z[[v]]<-factor(q,levels=unique(c(ref,keep)));assign(w,z)}}
 list(tr=a,te=b)
}
tmp<-prepare(d[d$peer_split=="train",],d[d$peer_split=="train",])$tr
basevars<-c(nums,cats,paste0(nums,"_NA"));basevars<-basevars[vapply(tmp[basevars],function(v)length(unique(v))>1,logical(1))]
rf<-readchars(file.path(ds,"outputs/LLM_predictions.csv"));for(v in c("actual","predicted","seed","has_text"))rf[[v]]<-as.numeric(rf[[v]])
score<-function(y,p,h)c(n=length(y),MAE=mean(abs(y-p)),RMSE=sqrt(mean((y-p)^2)),R2=1-sum((y-p)^2)/sum((y-mean(y))^2),host_macro_MAE=mean(tapply(abs(y-p),h,mean)))
settings<-readRDS(file.path(home,"peer_parameters.rds"))
stopifnot(settings$tree$cp==0,settings$tree$depth==12,settings$tree$bucket==25,settings$xgboost$rounds==624,settings$svr$cost==100,settings$neural_network$size==8)
seeds<-20261116:20261118;models<-c("Linear","Tree","RF","XGBoost","ExtraTrees","SVR","NN","Blend")
allpred<-list();allmetrics<-list();diagnostics<-list();formulas<-list();sizes<-list()
collect<-function(a){allpred[[length(allpred)+1]]<<-a$predictions;allmetrics[[length(allmetrics)+1]]<<-a$metrics;diagnostics[[length(diagnostics)+1]]<<-a$diagnostics}
flush<-function(){
 savecsv(do.call(rbind,allpred),"multimodel_predictions.csv");savecsv(do.call(rbind,allmetrics),"multimodel_metrics_by_fit.csv");savecsv(do.call(rbind,diagnostics),"multimodel_fit_diagnostics.csv")
}
scopes<-if(mode[1]=="baseline")"Peer_row_split"else c("Peer_row_split","Host_group_split")
for(scope in scopes){
 if(scope=="Peer_row_split"){a<-rbind(d[d$peer_split=="train",],d[d$peer_split=="validation",]);b<-d[d$peer_split=="test",]}else{a<-d[d$host_fold!=1,];b<-d[d$host_fold==1,]}
 overlap<-length(intersect(a$host_id,b$host_id));if(scope=="Host_group_split")stopifnot(overlap==0)
 sizes[[scope]]<-data.frame(scope=scope,development=nrow(a),holdout=nrow(b),overlap_hosts=overlap)
 pp<-prepare(a,b);tr<-pp$tr;te<-pp$te
 for(arm in if(mode[1]=="baseline")"Structured"else names(arms)){
  vars<-c(basevars,arms[[arm]]);vars<-vars[vapply(tr[vars],function(z)length(unique(z))>1,logical(1))]
  f0<-reformulate(vars,response="price_hkd")
  flm<-update(f0,.~.+splines::ns(accommodates,df=3)+splines::ns(quote_nights,df=3)+splines::ns(quote_lead_days,df=3)+room_type:accommodates)
  design<-function(z){mm<-model.matrix(reformulate(vars),z)[,-1,drop=FALSE];storage.mode(mm)<-"double";mm}
  xm<-design(tr);xt<-design(te);stopifnot(identical(colnames(xm),colnames(xt)))
  std<-apply(xm,2,sd);keep<-is.finite(std)&std>1e-8;xs<-xm[,keep,drop=FALSE];zs<-xt[,keep,drop=FALSE];center<-colMeans(xs)
  xs<-sweep(sweep(xs,2,center),2,std[keep],"/");zs<-sweep(sweep(zs,2,center),2,std[keep],"/")
  ym<-mean(tr$price_hkd);ys<-sd(tr$price_hkd);yy<-(tr$price_hkd-ym)/ys
  # Selected kernel bandwidth factor, normalized for the number of encoded input features.
  if(scope=="Peer_row_split"){
   gtr<-prepare(d[d$peer_split=="train",],d[d$peer_split=="train",])$tr
   gm<-design(gtr);gs<-apply(gm,2,sd);gamma_p<-sum(is.finite(gs)&gs>1e-8)
  }else gamma_p<-ncol(xs)
  gamma<-.1/gamma_p
  formulas[[length(formulas)+1]]<-data.frame(scope=scope,arm=arm,structural_or_text_predictors=length(vars),matrix_columns=ncol(xm),scaled_columns=ncol(xs),SVR_gamma_columns=gamma_p,SVR_gamma=gamma,linear_formula=paste(deparse(flm),collapse=" "))
  fitted<-list()
  for(model in models){
   ss<-if(model%in%c("Linear","Tree","SVR"))0L else seeds
   for(seed in ss){
    file<-file.path(cache,paste(scope,arm,model,seed,sep="_"));file<-paste0(file,".rds")
    if(file.exists(file)){result<-readRDS(file);collect(result);fitted[[paste(model,seed)]]<-result$predictions$predicted;next}
    cat(scope,arm,model,"seed",seed,"p",ncol(xm),"\n");flush.console()
    warn<-character();start<-Sys.time();rank<-NA_integer_;designcols<-NA_integer_;conv1<-NA_integer_;conv2<-NA_integer_
    pred<-withCallingHandlers({
     if(model=="Linear"){
      fit<-lm(flm,data=tr);rank<-fit$rank;designcols<-ncol(model.matrix(fit));as.numeric(predict(fit,newdata=te,rankdeficient="simple"))
     }else if(model=="Tree"){
      fit<-rpart::rpart(f0,data=tr,method="anova",control=rpart::rpart.control(cp=0,maxdepth=12,minbucket=25,minsplit=50,xval=0));as.numeric(predict(fit,newdata=te))
     }else if(model=="RF"){
      rr<-rf[rf$scope==scope&rf$arm==arm&rf$seed==seed,];rr<-rr[match(te$listing_id,rr$listing_id),];stopifnot(identical(rr$listing_id,te$listing_id),max(abs(rr$actual-te$price_hkd))<1e-8);rr$predicted
     }else if(model=="XGBoost"){
      fit<-xgboost::xgb.train(params=list(objective="reg:squarederror",eval_metric="rmse",max_depth=7,eta=.03,min_child_weight=5,subsample=.85,colsample_bytree=.85,lambda=5,nthread=2,seed=seed),data=xgboost::xgb.DMatrix(xm,label=tr$price_hkd),nrounds=624,verbose=0)
      as.numeric(predict(fit,xgboost::xgb.DMatrix(xt)))
     }else if(model=="ExtraTrees"){
      fit<-ranger::ranger(f0,data=tr,num.trees=800,mtry=24,min.node.size=2,splitrule="extratrees",num.random.splits=5,respect.unordered.factors="order",seed=seed,num.threads=2);as.numeric(predict(fit,data=te)$predictions)
     }else if(model=="SVR"){
      fit<-e1071::svm(x=xs,y=yy,type="eps-regression",kernel="radial",scale=FALSE,cost=100,gamma=gamma,epsilon=.1);as.numeric(predict(fit,zs))*ys+ym
     }else if(model=="NN"){
      pair<-c(101,202)+(seed-seeds[1]);nn<-lapply(pair,function(init){set.seed(init);nnet::nnet(xs,yy,size=8,decay=.1,linout=TRUE,maxit=400,MaxNWts=20000,trace=FALSE)})
      conv1<-nn[[1]]$convergence;conv2<-nn[[2]]$convergence;rowMeans(sapply(nn,function(fit)as.numeric(predict(fit,zs))))*ys+ym
     }else if(model=="Blend"){
      .1*fitted[[paste("RF",seed)]]+.7*fitted[[paste("XGBoost",seed)]]+.2*fitted[[paste("ExtraTrees",seed)]]
     }
    },warning=function(w){warn<<-unique(c(warn,conditionMessage(w)));invokeRestart("muffleWarning")})
    stopifnot(length(pred)==nrow(te),all(is.finite(pred)))
    pr<-data.frame(scope=scope,arm=arm,model=model,seed=seed,listing_id=te$listing_id,host_id=te$host_id,room_type=as.character(te$room_type),has_text=te$llm_has_text,actual=te$price_hkd,predicted=pred)
    groups<-list(All=rep(TRUE,nrow(te)),With_text=te$llm_has_text==1,Without_text=te$llm_has_text==0)
    met<-do.call(rbind,lapply(names(groups),function(g){ix<-groups[[g]];data.frame(scope=scope,arm=arm,model=model,seed=seed,group=g,as.list(score(te$price_hkd[ix],pred[ix],te$host_id[ix])))}))
    diag<-data.frame(scope=scope,arm=arm,model=model,seed=seed,seconds=as.numeric(difftime(Sys.time(),start,units="secs")),predictor_columns=ncol(xm),scaled_columns=ncol(xs),linear_rank=rank,linear_design_columns=designcols,NN_convergence_1=conv1,NN_convergence_2=conv2,negative_predictions=sum(pred<0),warnings=paste(warn,collapse=" | "))
    result<-list(predictions=pr,metrics=met,diagnostics=diag);saveRDS(result,file);collect(result);fitted[[paste(model,seed)]]<-pred
   }
  }
  flush();cat("Completed",scope,arm,"\n");flush.console()
 }
}
savecsv(do.call(rbind,formulas),"multimodel_formulas.csv");savecsv(do.call(rbind,sizes),"multimodel_splits.csv")
m<-do.call(rbind,allmetrics);summary<-do.call(rbind,lapply(split(m,list(m$scope,m$arm,m$model,m$group),drop=TRUE),function(a)data.frame(scope=a$scope[1],arm=a$arm[1],model=a$model[1],group=a$group[1],n=a$n[1],fits=nrow(a),MAE=mean(a$MAE),RMSE=mean(a$RMSE),R2=mean(a$R2),MAE_min=min(a$MAE),MAE_max=max(a$MAE))))
savecsv(summary,"multimodel_summary.csv")
capture.output(sessionInfo(),file=file.path(out,"multimodel_sessionInfo.txt"))
if(mode[1]=="baseline"){
 old<-read.csv(file.path(src,"ML_price_outputs/new_family_comparison.csv"));map<-c(Linear="1 Linear regression",Tree="2 Regression tree",RF="3 Random forest",XGBoost="4 XGBoost",ExtraTrees="5 Extra Trees",Blend="6 Validation blend",SVR="7 RBF-SVR",NN="8 Neural network")
 z<-m[m$group=="All"&(m$seed==0|m$seed==seeds[1]),];ix<-match(map[z$model],old$model);stopifnot(!anyNA(ix))
 comparison<-data.frame(model=z$model,peer_MAE=old$MAE[ix],rerun_MAE=z$MAE,peer_RMSE=old$RMSE[ix],rerun_RMSE=z$RMSE,peer_R2=old$R2[ix],rerun_R2=z$R2)
 savecsv(comparison,"peer_baseline_reproduction.csv");print(comparison,row.names=FALSE)
}else print(summary[summary$group=="All"&summary$scope=="Peer_row_split",],row.names=FALSE)
