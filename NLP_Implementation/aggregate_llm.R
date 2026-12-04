# Aggregate review-level labels to one listing-level row, entirely in R.
if(.Platform$OS.type=="windows")invisible(try(Sys.setlocale("LC_CTYPE","English_United States.utf8"),silent=TRUE))
options(stringsAsFactors=FALSE)
args<-commandArgs(FALSE);home<-dirname(normalizePath(sub("^--file=","",args[grepl("^--file=",args)])[1],winslash="/"))
out<-file.path(home,"outputs");x<-readRDS(file.path(out,"LLM_input.rds"));r<-x$reviews
if (is.null(r$has_cjk)) r$has_cjk <- grepl("[\u4e00-\u9fff]", r$text_sent, perl=TRUE)
z<-read.csv(file.path(out,"LLM_review_labels.csv"));stopifnot(nrow(z)==nrow(r),!anyDuplicated(z$opaque_id),setequal(z$opaque_id,r$opaque_id))
z<-z[match(r$opaque_id,z$opaque_id),];stopifnot(identical(z$opaque_id,r$opaque_id))
r<-cbind(r,z[-1]);ixs<-split(seq_len(nrow(r)),r$listing_id)
features<-lapply(ixs,function(ix){a<-r[ix,];n<-nrow(a)
 f<-c(llm_has_text=1,llm_log_sample_n=log1p(n),llm_log_mean_chars=log1p(mean(a$sent_chars)),
 llm_cjk_share=mean(a$has_cjk),llm_truncated_share=mean(a$was_truncated),llm_overall_valid_share=mean(a$overall!=9))
 evaluable<-a$overall[a$overall!=9]
 for(code in c(-1,0,1,2))f[paste0("overall_",c("negative","neutral","positive","mixed")[match(code,c(-1,0,1,2))])]<-if(length(evaluable))mean(evaluable==code)else NA_real_
 for(v in x$aspects){b<-a[[v]];signed<-ifelse(b==1,1,ifelse(b==-1,-1,0))
  f[paste0("aspect_",v,"_mention")]<-mean(b!=9)
  f[paste0("aspect_",v,"_net")]<-mean(signed)
  f[paste0("aspect_",v,"_concern")]<-mean(b%in%c(-1,2))
 }
 data.frame(listing_id=a$listing_id[1],as.list(f),check.names=FALSE)
})
f<-do.call(rbind,features);d<-data.frame(listing_id=x$listing_ids);ix<-match(d$listing_id,f$listing_id)
d<-cbind(d,f[ix,-1,drop=FALSE]);d$llm_has_text[is.na(d$llm_has_text)]<-0
# Unreviewed semantic features remain NA, never zero/neutral; imputation is training-only downstream.
write.csv(d,file.path(out,"LLM_listing_features.csv"),row.names=FALSE,na="",fileEncoding="UTF-8")
dist<-do.call(rbind,lapply(c("overall",x$aspects),function(v){tt<-table(factor(r[[v]],levels=c(-1,0,1,2,9)));data.frame(aspect=v,code=c(-1,0,1,2,9),n=as.integer(tt),share=as.integer(tt)/nrow(r))}))
write.csv(dist,file.path(out,"LLM_label_distribution.csv"),row.names=FALSE)
review_summary<-data.frame(listing_id=names(ixs),sampled_reviews=vapply(ixs,length,integer(1)))
write.csv(review_summary,file.path(out,"LLM_review_counts.csv"),row.names=FALSE)
cat("Aggregated",nrow(r),"reviews for",nrow(f),"listings;",sum(d$llm_has_text==0),"listings have no usable comment.\n")
