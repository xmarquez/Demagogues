library(dplyr)
path <- "exports/v2-20261220/accounting.txt"
d <- read.delim(path,header=FALSE,sep="|",colClasses="character",
                col.names=c("id","task","state","seconds","n","cpu","rss","vm","start","end","node"))
gib <- function(s) {
  units <- c(K=2^-20,M=2^-10,G=1,T=1024)
  as.numeric(sub("[KMGT]$","",s))*unname(units[substring(s,nchar(s))])
}
duration <- function(s) {
  hms <- rev(as.numeric(strsplit(s,":",fixed=TRUE)[[1]]))
  sum(hms*60^(seq_along(hms)-1))
}
j <- filter(d,!grepl("[.]",id)) |>
  mutate(stage=case_when(startsWith(task,"v2-ctrl") ~ "disjoint",
                         startsWith(task,"v2-fit") | task=="v2-smoke" ~ "models",
                         startsWith(task,"v2-mat") ~ "matrix",
                         task=="v2-env" ~ "environment",
                         TRUE ~ "extract"),
         allocated=as.numeric(seconds)*as.numeric(n),
         used=vapply(cpu,duration,numeric(1)),status=sub(" by .*","",state),
         rss_gib=gib(d$rss[match(paste0(id,".batch"),d$id)]))
stopifnot(all(j$status %in% c("COMPLETED","CANCELLED")),!anyDuplicated(j$id),
          sum(j$status=="COMPLETED" & j$stage=="extract")==216,
          sum(j$status=="COMPLETED" & j$stage=="models")==32)
tab <- j |> group_by(stage,status) |>
  summarise(tasks=n(),allocated_hours=sum(allocated)/3600,used_hours=sum(used)/3600,
            efficiency=sum(used)/sum(allocated),rss=max(rss_gib,na.rm=TRUE),.groups="drop")
print(tab,width=Inf)
print(c(allocated=sum(j$allocated)/3600,used=sum(j$used)/3600,
        overall=sum(j$used)/sum(j$allocated),
        completed=with(filter(j,status=="COMPLETED"),sum(used)/sum(allocated))))
print(max(cumsum(tapply(c(as.integer(j$n),-as.integer(j$n)),c(j$start,j$end),sum))))
write.csv(tab,"data/v2_20261220/accounting.csv",row.names=FALSE)
