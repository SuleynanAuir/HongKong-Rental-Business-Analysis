# R-only input preparation. Character IDs are preserved without floating-point conversion.
if(.Platform$OS.type=="windows")invisible(try(Sys.setlocale("LC_CTYPE","English_United States.utf8"),silent=TRUE))
options(stringsAsFactors=FALSE,warn=1)
args<-commandArgs(FALSE);home<-dirname(normalizePath(sub("^--file=","",args[grepl("^--file=",args)])[1],winslash="/"))
ef<-dirname(home);out<-file.path(home,"outputs");dir.create(out,showWarnings=FALSE)
.libPaths(c(file.path(home,"r_lib"),.libPaths()))
readchars<-function(p)read.csv(p,colClasses="character",fileEncoding="UTF-8-BOM",na.strings=c("","NA"),check.names=FALSE)
src<-file.path(home,"data/source_project")
d<-readchars(file.path(src,"Cleaned_data/clean_listings.csv"))
s<-readchars(file.path(src,"ML_price_outputs/split.csv"))
inputs <- commandArgs(TRUE)
if (length(inputs) != 1L || !file.exists(inputs[1])) {
  stop("Usage: Rscript prepare_llm.R /path/to/clean_reviews.csv", call. = FALSE)
}
r <- readchars(inputs[1])
stopifnot(nrow(d)==5123,nrow(r)==105556,!anyDuplicated(paste(r$listing_id,r$review_id,sep="_")))
ix<-match(r$listing_id,d$listing_id)
valid<-!is.na(ix)&!is.na(r$comments)&nzchar(trimws(r$comments))&!is.na(r$date)&r$date<=d$scrape_date[ix]
r<-r[valid,];r<-r[order(r$listing_id,r$date,r$review_id),]
bylisting<-split(seq_len(nrow(r)),r$listing_id)
selected<-unlist(lapply(bylisting,function(ix)ix[unique(round(seq(1,length(ix),length.out=min(5,length(ix)))))]),use.names=FALSE)
a<-r[selected,];a$source_chars<-nchar(a$comments,type="chars");a$was_truncated<-a$source_chars>1600
# Remove direct contact strings before sending text; identifiers and reviewer names are never sent as fields.
clean<-gsub("https?://[^[:space:]]+|www\\.[^[:space:]]+","[URL]",a$comments,perl=TRUE)
clean<-gsub("[[:alnum:]_.+-]+@[[:alnum:].-]+\\.[[:alpha:]]{2,}","[EMAIL]",clean,perl=TRUE)
clean<-gsub("(?<![[:digit:]])\\+?[[:digit:]][[:digit:] ()-]{7,}[[:digit:]]","[PHONE]",clean,perl=TRUE)
a$text_sent<-substr(clean,1,1600);a$sent_chars<-nchar(a$text_sent,type="chars");a$opaque_id<-seq_len(nrow(a))
a$peer_split<-s$split[match(a$listing_id,s$listing_id)]
# Pilot contains development comments only, with CJK, Latin and potential mixed/negative examples.
cjk<-grepl("[\u4e00-\u9fff]",a$text_sent,perl=TRUE);latin<-grepl("[A-Za-z]",a$text_sent)
negative_hint<-grepl("noisy|dirty|small|however|but |吵|脏|但是|不过",a$text_sent,ignore.case=TRUE)
take<-function(ix,n)if(length(ix))ix[unique(round(seq(1,length(ix),length.out=min(n,length(ix)))))]else integer()
dev<-a$peer_split=="train"
pilot<-unique(c(take(which(dev&cjk&negative_hint),8),take(which(dev&!cjk&latin&negative_hint),8),take(which(dev&cjk),8),take(which(dev&!cjk&latin),8)))
rest<-setdiff(seq_len(nrow(a)),pilot);ord<-c(pilot,rest)
batches<-split(ord,ceiling(seq_along(ord)/16))
# Keep pilot in separate batches, preventing accidental holdout text in the initial quality check.
batches<-c(split(pilot,ceiling(seq_along(pilot)/16)),split(rest,ceiling(seq_along(rest)/16)))
names(batches)<-sprintf("batch_%04d",seq_along(batches))
saveRDS(list(reviews=a,batches=batches,pilot_batches=seq_len(ceiling(length(pilot)/16)),
 listing_ids=d$listing_id,aspects=c("cleanliness","noise","transport","space","host_service","checkin","location","view","comfort")),file.path(out,"LLM_input.rds"))
write.csv(a[c("opaque_id","listing_id","review_id","date","source_chars","sent_chars","was_truncated","peer_split")],file.path(out,"LLM_sample_manifest.csv"),row.names=FALSE,na="",fileEncoding="UTF-8")
stats<-data.frame(raw_reviews=105556,eligible_reviews=nrow(r),listings_total=nrow(d),reviewed_listings=length(unique(r$listing_id)),
 sampled_reviews=nrow(a),sampled_listings=length(unique(a$listing_id)),pilot_reviews=length(pilot),batches=length(batches),truncated_reviews=sum(a$was_truncated),input_chars=sum(a$sent_chars))
write.csv(stats,file.path(out,"LLM_sampling_summary.csv"),row.names=FALSE);print(stats)
stopifnot(length(batches)<=900,sum(a$sent_chars)<=23000000)
