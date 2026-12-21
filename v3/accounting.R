# Include the first six preparation tasks that finished the writes but
# returned the wrong status. Two cancelled dependency arrays used no CPU.
path <- "exports/v3-20261220/checks/accounting.txt"
d <- read.delim(path,header=FALSE,sep="|",colClasses="character",
                col.names=c("id","task","state","seconds","n","cpu","rss","vm","start","end","node"))
duration <- function(s) {
  hms <- rev(as.numeric(strsplit(s,":",fixed=TRUE)[[1]]))
  sum(hms*60^(seq_along(hms)-1))
}
j <- subset(d,!grepl("[.]",id) & as.numeric(seconds)>0)
stopifnot(!anyDuplicated(j$id),all(j$state=="COMPLETED" | (j$state=="FAILED" & j$task=="v3-prep")))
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
write.csv(x,"data/v3_20261220/accounting.csv",row.names=FALSE)
