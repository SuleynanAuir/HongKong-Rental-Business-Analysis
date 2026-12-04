# Sourced after home/ds/src are defined; rejects stale caches when inputs/settings change.
.mm_paths<-c(file.path(src,"Cleaned_data/clean_listings.csv"),file.path(src,"ML_price_outputs/split.csv"),
 file.path(ds,"outputs/LLM_listing_features.csv"),file.path(ds,"outputs/LLM_listing_assignment.csv"),file.path(ds,"outputs/LLM_predictions.csv"),
 file.path(home,"peer_parameters.rds"),file.path(home,"run_models.R"))
.mm_now<-list(md5=unname(tools::md5sum(.mm_paths)),files=basename(.mm_paths),R=R.version.string,
 packages=vapply(c("rpart","ranger","xgboost","e1071","nnet"),function(p)as.character(packageVersion(p)),character(1)))
.mm_provenance_file<-file.path(out,"input_provenance.rds")
if(file.exists(.mm_provenance_file)){
 .mm_old<-readRDS(.mm_provenance_file)
 if(!identical(.mm_old,.mm_now))stop("Inputs, code, settings or R/package versions changed. Use a fresh outputs directory; cached predictions must not be reused.",call.=FALSE)
}else saveRDS(.mm_now,.mm_provenance_file)
write.csv(data.frame(file=.mm_now$files,md5=.mm_now$md5),file.path(out,"input_checksums.csv"),row.names=FALSE)
rm(.mm_paths,.mm_now,.mm_provenance_file)
