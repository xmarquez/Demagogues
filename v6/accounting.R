# One record per allocated task, with sampled peak memory from its batch step.
base <- "exports/v6-20261222"
file6 <- file.path(base,"extra/all-jobs.txt")
if(!file.exists(file6))file6 <- file.path(base,"accounting.txt")
raw <- read.delim(file6,sep="|",header=FALSE,colClasses="character",
   col.names=c("id","task","state","seconds","cores","cpu","rss","vm","start","end","node"))
d <- subset(raw,!grepl("[.]",id))
stopifnot(!anyDuplicated(d$id),all(d$state%in%c("COMPLETED","FAILED","TIMEOUT","OUT_OF_MEMORY")|startsWith(d$state,"CANCELLED")))
jobs <- read.table(file.path(base,"state/jobs"),colClasses="character")
stopifnot(all(jobs$V2%in%sub("_.*$","",d$id)))
duration <- function(cpu){
  s <- strsplit(cpu,"-",fixed=TRUE)[[1]]
  u <- rev(as.numeric(strsplit(tail(s,1),":",fixed=TRUE)[[1]]))
  sum(u*60^(seq_along(u)-1))+if(length(s)>1)86400*as.numeric(s[1]) else 0
}
rss <- raw$rss[match(paste0(d$id,".batch"),raw$id)]
unit <- sub("^[0-9.]+","",rss)
d$peak_gib <- as.numeric(sub("[KMGT]$","",rss))*unname(c(K=1024^-2,M=1024^-1,G=1,T=1024)[unit])
d$used <- vapply(d$cpu,duration,numeric(1))/3600
d$allocated <- as.numeric(d$seconds)*as.numeric(d$cores)/3600
d$state[startsWith(d$state,"CANCELLED")] <- "CANCELLED"
d$n <- 1
stopifnot(all(is.finite(d$used)),all(is.finite(d$allocated)))
a <- aggregate(cbind(n,allocated,used)~task+state,d,sum)
a$efficiency <- a$used/a$allocated
a <- merge(a,aggregate(peak_gib~task+state,d,max),by=c("task","state"),all.x=TRUE)
print(a)
print(c(used=sum(d$used),allocated=sum(d$allocated),efficiency=sum(d$used)/sum(d$allocated),
  peak=max(cumsum(tapply(c(as.numeric(d$cores),-as.numeric(d$cores)),c(d$start,d$end),sum)))))
write.csv(a,"data/v6_20261222/accounting.csv",row.names=FALSE)
