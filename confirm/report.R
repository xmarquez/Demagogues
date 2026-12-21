# Aggregate exported results and check all planned comparisons before publication.
if (.Platform$OS.type=="windows") invisible(Sys.setlocale("LC_CTYPE",".UTF-8"))
suppressPackageStartupMessages(library(dplyr))
root <- commandArgs(TRUE)[1]
out <- file.path(root,"summary")
dir.create(out,showWarnings=FALSE)
save_table <- function(d, name) write.csv(d,file.path(out,paste0(name,".csv")),row.names=FALSE)
years <- sort(c(seq(1800,2000,20),1830,1990))
read_all <- function(name) bind_rows(lapply(years,function(y) {
  tab <- read.csv(file.path(root,"results",paste0(y,"-",name,".csv")),fileEncoding="UTF-8")
  if (!("year" %in% names(tab)) && name!="transfer") tab$year <- y
  if ("year" %in% names(tab)) stopifnot(all(tab$year==y))
  tab
}))
metrics <- read_all("metrics")
audit <- read_all("audit")
boot <- read_all("boot")
stopifnot(nrow(metrics)==62,!anyDuplicated(metrics[c("year","method")]),
          all(is.finite(metrics$ap)),nrow(boot)==62000,all(is.finite(boot$ap)),
          !anyDuplicated(boot[c("year","method","replicate")]),
          all(audit$volumes[audit$role=="test"]==200),
          sum(audit$volumes)==38560)
same <- inner_join(metrics,filter(boot,replicate==0),by=c("year","method"))
stopifnot(nrow(same)==62,max(abs(same$ap.x-same$ap.y))<1e-8)
save_table(audit,"audit")
save_table(metrics,"metrics")
save_table(read_all("terms"),"terms")
summary <- metrics |> group_by(year) |>
  summarise(n=max(cap),pages=first(pages),positive=first(positives),prevalence=first(prevalence),
            baseline=ap[method=="baseline"],standard=ap[method=="standard"],
            full=ap[method=="full"],masked=ap[method=="masked"],gain=full-baseline,
            retention=masked/full,precision=precision[method=="full"],recall=recall[method=="full"],
            f1=f1[method=="full"],.groups="drop")
save_table(summary,"by_decade")
wide <- tidyr::pivot_wider(boot,names_from="method",values_from="ap")
stopifnot(nrow(wide)==13000, !anyNA(wide$full),!anyNA(wide$masked))
interval <- function(name,z) {
  draws <- z |> group_by(replicate) |>
    summarise(combined=mean(full-baseline),volume=mean(standard-baseline),
              negatives=mean(full-standard),mask_cost=mean(full-masked),
              last_thousand=mean(standard-intermediate),.groups="drop") |>
    tidyr::pivot_longer(-replicate,names_to="contrast")
  draws |> filter(is.finite(value)) |> group_by(contrast) |>
    summarise(scope=name,estimate=value[replicate==0],lo=quantile(value[replicate>0],.025),
              hi=quantile(value[replicate>0],.975),.groups="drop")
}
int <- bind_rows(interval("3000",filter(wide,year>=1840)),interval("all",wide),
                 bind_rows(lapply(years,function(y) interval(as.character(y),filter(wide,year==y)))))
save_table(int,"intervals")
save_table(metrics |> filter(year>=1840) |> group_by(method) |>
    summarise(across(c(ap,roc,f1,f1_half,precision,recall,raw_loss,loss,prevalence),mean),.groups="drop"),
    "methods")
transfer <- read_all("transfer")
diag <- inner_join(filter(transfer,from==to),metrics,by=c("from"="year","method"))
stopifnot(nrow(transfer)==338,nrow(diag)==26,max(abs(diag$ap.x-diag$ap.y))<1e-8,
          !anyDuplicated(transfer[c("from","to","method")]))
transfer <- transfer |> group_by(to,method) |> mutate(retained=ap/ap[from==to]) |> ungroup()
save_table(transfer,"transfer")
save_table(transfer |> filter(from>=1840,to>=1840,from!=to) |>
    group_by(method, gap=cut(abs(from-to),c(0,20,90,200),labels=c("10-20","30-90","100-160"))) |>
    summarise(pairs=n(),mean_retained=mean(retained),.groups="drop"),"distance")
st <- read_all("stability")
gr <- read_all("groups")
stopifnot(nrow(st)==130,nrow(gr)==650,all(is.finite(st$ari)),
          all(is.finite(st$filter_ari)),!anyDuplicated(st[c("year","mode","k")]))
size <- gr |> group_by(year,mode,k) |> summarise(n=sum(train),m=sum(held),.groups="drop") |>
  inner_join(st,by=c("year","mode","k"))
stopifnot(nrow(size)==130,all(size$n==size$training),all(size$m==size$heldout))
save_table(gr,"groups")
save_table(st,"stability")
# Post hoc markers from inspecting the pilot. These are descriptive summaries
# of the top terms, never inputs to the clustering or the choice of k.
markers <- list(classical=c("athens","athenians","athenian","sparta","solon","pericles"),
                electoral=c("party","parties","elections","election","electoral","voters","vote"))
words <- strsplit(gr$terms," ",fixed=TRUE)
tags <- bind_rows(lapply(names(markers), function(m) {
  gr |> mutate(theme=m, matched=vapply(words,function(w) sum(w %in% markers[[m]]),integer(1))) |>
    group_by(year,mode,theme,k) |> summarise(max_hits=max(matched),.groups="drop") |>
    group_by(year,mode,theme) |> summarise(settings=sum(max_hits>=3),.groups="drop")
}))
save_table(tags,"themes")
save_table(st |> group_by(mode,k) |>
    summarise(median_ari=median(ari),lo=min(ari),hi=max(ari),filter_ari=median(filter_ari),
              .groups="drop"),"agreement")
print(summary,width=Inf)
print(head(int,9))
