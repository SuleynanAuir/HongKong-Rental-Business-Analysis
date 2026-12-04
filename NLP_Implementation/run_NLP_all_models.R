# Full R reproduction. Saved LLM labels are reused; no API is called.
.nlp_ofile<-tryCatch(sys.frame(1)$ofile,error=function(e)NULL)
if(!is.null(.nlp_ofile)){
 .nlp_home<-dirname(normalizePath(.nlp_ofile,winslash="/"))
}else{
 .nlp_args<-commandArgs(FALSE);.nlp_file<-sub("^--file=","",.nlp_args[grepl("^--file=",.nlp_args)])
 .nlp_home<-if(length(.nlp_file))dirname(normalizePath(.nlp_file[1],winslash="/"))else getwd()
}
.libPaths(c(file.path(.nlp_home,"r_lib"),.libPaths()))
.nlp_need<-c("ranger","rpart","nnet","xgboost","e1071")
if(!all(vapply(.nlp_need,requireNamespace,logical(1),quietly=TRUE)))stop("Install required R packages first: install.packages(c('ranger','rpart','nnet','xgboost','e1071')). No API key is needed.",call.=FALSE)
if(.Platform$OS.type=="windows")Sys.setenv(LC_ALL="English_United States.utf8",LANG="en_US.UTF-8")
dir.create(file.path(.nlp_home,"outputs"),showWarnings=FALSE)
if (!file.exists(file.path(.nlp_home,"outputs","LLM_input.rds"))) stopifnot(file.copy(file.path(.nlp_home,"data","LLM_aggregation_input.rds"),file.path(.nlp_home,"outputs","LLM_input.rds")))
stopifnot(file.copy(file.path(.nlp_home,"data","LLM_review_labels.csv"),file.path(.nlp_home,"outputs","LLM_review_labels.csv"),overwrite=TRUE))
.nlp_Rscript<-file.path(R.home("bin"),if(.Platform$OS.type=="windows")"Rscript.exe"else"Rscript")
for(.nlp_step in c("aggregate_llm.R","summarize_text.R","run_llm_models.R","multimodel/run_models.R","multimodel/summarize_verify.R")){
 cat("Running",.nlp_step,"\n")
 .nlp_status<-system2(.nlp_Rscript,args=shQuote(file.path(.nlp_home,.nlp_step)))
 if(.nlp_status!=0)stop(paste("Stopped at",.nlp_step),call.=FALSE)
}
cat("Completed full cross-family reproduction; see multimodel/outputs/multimodel_wide.csv. No API was called.\n")
