args<-commandArgs(FALSE);home<-dirname(normalizePath(sub("^--file=","",args[grepl("^--file=",args)])[1],winslash="/"));out<-file.path(home,"outputs")
d<-read.csv(file.path(out,"LLM_label_distribution.csv"))
themes<-do.call(rbind,lapply(setdiff(unique(d$aspect),"overall"),function(v){a<-d[d$aspect==v,];mentioned<-sum(a$n[a$code!=9]);concerns<-sum(a$n[a$code%in%c(-1,2)]);data.frame(aspect=v,mentioned_n=mentioned,mention_share=mentioned/sum(a$n),negative_or_mixed_n=concerns,concern_share_all=concerns/sum(a$n),concern_share_of_mentions=concerns/mentioned)}))
themes<-themes[order(themes$mention_share,decreasing=TRUE),];write.csv(themes,file.path(out,"LLM_aspect_summary.csv"),row.names=FALSE);print(themes,row.names=FALSE,digits=5)
