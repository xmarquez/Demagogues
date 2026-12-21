# Compare reader performance only within each outcome. Use the same decades for all three.
if(.Platform$OS.type=="windows")invisible(Sys.setlocale("LC_CTYPE",".UTF-8"))
library(dplyr)
out <- "data/v5_20261221"
read_tab <- function(name)read.csv(file.path(out,paste0(name,".csv")),fileEncoding="UTF-8",na.strings="")
m <- read_tab("performance")
s <- read_tab("support")
common <- m |> filter(cap==3000,tag=="elastic") |> count(year) |> filter(n==3) |> pull(year)
stopifnot(length(common)>0)
message("Common decades with 3,000 selected training volumes: ",paste(common,collapse=", "))
tab <- filter(m,year%in%common) |> group_by(target,tag) |>
  summarise(decades=n(),mean_prevalence=mean(hits/pages),across(c(ap,roc,f1,loss),mean),.groups="drop")
print(tab)
print(filter(m,tag=="elastic") |> group_by(target) |>
      summarise(decades=n(),test_volumes=sum(test_n),test_pages=sum(pages),test_pos=sum(hits)))
w <- unique(m$target)
grid <- merge(m[c("target","year","tag","cap")],data.frame(word=w),by=NULL) |> filter(target!=word)
mutual <- grid |> left_join(filter(s,pos=="all"),by=c("target","year","tag","word")) |>
  mutate(draws=coalesce(draws,0L),mass=coalesce(mass,0),common_cap=year%in%common) |>
  select(-pos) |> arrange(target,word,year,tag)
stopifnot(nrow(mutual)==2*nrow(m))
print(mutual |> filter(common_cap) |> group_by(target,word,tag) |>
        summarise(top_50=sum(draws),possible=n()*5,all_five=sum(draws==5),.groups="drop"),n=24)
write.csv(tab,file.path(out,"common.csv"),row.names=FALSE)
write.csv(mutual,file.path(out,"crosswords.csv"),row.names=FALSE,na="")
