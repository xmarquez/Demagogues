# Read an unformatted pipe-delimited sacct export. Exclude child steps.
root <- "exports/v5-20261221"
files <- list.files(root,"^acct-.*[.]txt$",full.names=TRUE)
stopifnot(length(files)>0L)
d <- do.call(rbind,lapply(files,read.delim,sep="|",header=FALSE,colClasses="character",
          col.names=c("id","task","state","seconds","n","cpu","rss","vm","start","end","node")))
steps <- subset(d,grepl("[.]batch$",id))
d <- subset(d,!grepl("[.]",id))
rss <- steps$rss[match(paste0(d$id,".batch"),steps$id)]
unit <- sub("^[0-9.]+","",rss)
scale <- c(K=1024^-2,M=1024^-1,G=1,T=1024)
stopifnot(all(is.na(rss)|rss==""|unit%in%names(scale)))
d$max_rss_gib <- as.numeric(sub("[KMGT]$","",rss))*unname(scale[unit])
stopifnot(!anyDuplicated(d$id),all(d$state%in%c("COMPLETED","FAILED","TIMEOUT","OUT_OF_MEMORY")|startsWith(d$state,"CANCELLED")))
duration <- function(x){
  v <- strsplit(x,"-",fixed=TRUE)[[1]]
  units <- as.numeric(rev(strsplit(tail(v,1),":",fixed=TRUE)[[1]]))
  sum(units*60^(seq_along(units)-1))+if(length(v)>1)86400*as.numeric(v[1]) else 0
}
d$used <- vapply(d$cpu,duration,numeric(1))/3600
d$allocated <- as.numeric(d$seconds)*as.numeric(d$n)/3600
d$tasks <- 1
d$state[startsWith(d$state,"CANCELLED")] <- "CANCELLED"
tab <- aggregate(cbind(tasks,allocated,used)~task+state,d,sum)
tab$efficiency <- tab$used/tab$allocated
names(tab)[4:5] <- c("allocated_cpu_hours","used_cpu_hours")
peak <- aggregate(max_rss_gib~task+state,d,max)
tab <- merge(tab,peak,by=c("task","state"),all.x=TRUE)
print(tab)
print(c(peak_cpus=max(cumsum(tapply(c(as.numeric(d$n),-as.numeric(d$n)),c(d$start,d$end),sum)))))
m <- subset(d,task%in%c("lf-linear","lf-tree"))
print(c(model_efficiency=sum(m$used)/sum(m$allocated)))
for(flag in c(FALSE,TRUE)){
  z <- if(flag)d else subset(d,!task%in%c("lf-source","lf-design","lf-archive","lf-reconcile"))
  print(c(jobs=nrow(z),used=sum(z$used),allocated=sum(z$allocated),efficiency=sum(z$used)/sum(z$allocated)))
}
write.csv(tab,"data/v5_20261221/accounting.csv",row.names=FALSE)
