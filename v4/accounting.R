# Elapsed times are seconds. Short Slurm TotalCPU values have only MM:SS.
d <- read.delim("exports/v4-20261221/results/accounting.txt",header=FALSE,sep="|",colClasses="character",
                col.names=c("id","task","state","seconds","n","cpu","rss","vm","start","end","node"))
duration <- function(s) {
  hms <- rev(as.numeric(strsplit(s,":",fixed=TRUE)[[1]]))
  sum(hms*60^(seq_along(hms)-1))
}
j <- subset(d,!grepl("[.]",id))
stopifnot(!anyDuplicated(j$id),all(j$state=="COMPLETED"),nrow(j)==381)
j$allocated <- as.numeric(j$seconds)*as.numeric(j$n)
j$used <- vapply(j$cpu,duration,numeric(1))
stopifnot(all(is.finite(j$used)),all(j$used>0),all(j$allocated>0))
j$tasks <- 1
x <- aggregate(cbind(tasks,allocated,used)~task,j,sum)
x$efficiency <- x$used/x$allocated
x$used <- x$used/3600
x$allocated <- x$allocated/3600
names(x)[3:4] <- c("allocated_cpu_hours","used_cpu_hours")
print(x)
print(c(allocated=sum(j$allocated)/3600,used=sum(j$used)/3600,efficiency=sum(j$used)/sum(j$allocated)))
print(max(cumsum(tapply(c(as.integer(j$n),-as.integer(j$n)),c(j$start,j$end),sum))))
write.csv(x,"data/v4_20261221/accounting.csv",row.names=FALSE)
