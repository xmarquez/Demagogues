# Rscript --vanilla shared_turns/usage.R after fetch.ps1
source("shared_turns/common.R")
raw <- read.delim(file.path(private,"usage.txt"),sep="|",header=FALSE,quote="",colClasses="character",fill=TRUE)
names(raw)[1:7] <- c("id","name","state","seconds","cpus","used","rss")
jobs <- subset(raw,name=="sb-turns")
stopifnot(nrow(jobs)==15,all(jobs$state=="COMPLETED"),all(jobs$cpus=="2"),
          !anyDuplicated(jobs$id),identical(sort(as.integer(sub(".*_","",jobs$id))),0:14))
seconds <- function(s) {
  x <- strsplit(s,":",fixed=TRUE)[[1]]
  stopifnot(length(x)%in%2:3)
  sum(rev(as.numeric(x))*60^(seq_along(x)-1))
}
peak <- raw$rss[match(paste0(jobs$id,".batch"),raw$id)]
stopifnot(all(grepl("^[0-9.]+[KMG]$",peak)))
gib <- as.numeric(sub(".$","",peak))*c(K=1024^-2,M=1024^-1,G=1)[sub(".*(.)$","\\1",peak)]
spent <- vapply(jobs$used,seconds,numeric(1))
reserved <- as.numeric(jobs$seconds)*as.numeric(jobs$cpus)
stopifnot(all(spent>0),all(reserved>0),all(gib>0))
stats <- data.frame(tasks=nrow(jobs),cpu_hours=sum(spent)/3600,allocated_hours=sum(reserved)/3600,
  efficiency=sum(spent)/sum(reserved),min_efficiency=min(spent/reserved),
  max_sampled_gib=max(gib),max_elapsed_minutes=max(as.numeric(jobs$seconds))/60)
save_table(stats,"usage")
print(stats)
