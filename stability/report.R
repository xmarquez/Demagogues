# Check and summarize every fit and planned pair. Run at the project root.
if (.Platform$OS.type=="windows") invisible(Sys.setlocale("LC_CTYPE",".UTF-8"))
suppressPackageStartupMessages(library(dplyr))
source("R/coefficient_stability.R")
root <- "exports/stability-20261220"
out <- "data/stability_20261220"
save_table <- function(d,name) write.csv(d,file.path(out,paste0(name,".csv")),row.names=FALSE,fileEncoding="UTF-8")
years <- c(1860,1940,1990)
load_study <- function(mode) {
  members <- read.delim(file.path(root,if(mode=="fit") "members.tsv" else "disjoint.tsv"),
                        colClasses="character")
  tab <- list()
  for (y in years) {
    stem <- file.path(root,"results",paste0(mode,"-",y))
    metrics <- read.csv(paste0(stem,"-metrics.csv"))
    beta <- readRDS(paste0(stem,"-beta.rds"))
    stopifnot(length(beta)==20, nrow(metrics)==20,all(metrics$year==y),
              all(is.finite(metrics$ap)),!anyDuplicated(metrics[c("rep","cap")]))
    for (i in seq_along(beta)) {
      z <- metrics[i,]
      s <- members[members$period==y & members$rep==z$rep &
                   as.integer(members$position)<=z$cap,]
      stopifnot(nrow(s)==z$cap,!anyDuplicated(s$bib),!anyDuplicated(s$htid),
                !any(startsWith(names(beta[[i]]),"democracy_")))
      tab[[length(tab)+1]] <- list(m=z,beta=beta[[i]],books=s$htid,keys=s$bib)
    }
  }
  tab
}
study <- function(tab,mode,unit) {
  m <- bind_rows(lapply(tab,"[[","m"))
  p <- lapply(tab,function(x) coefficient_mass(x$beta,unit=="word"))
  m <- mutate(m,study=mode,unit=unit,entropy=vapply(p,coefficient_entropy,numeric(1)),
              support=lengths(p))
  ranked <- bind_rows(lapply(seq_along(p),function(i) {
    z <- head(p[[i]],50)
    data.frame(study=mode,unit=unit,year=m$year[i],cap=m$cap[i],rep=m$rep[i],
               rank=seq_along(z),word=names(z),mass=unname(z))
  }))
  idx <- t(combn(nrow(m),2))
  i <- idx[,1]
  j <- idx[,2]
  keep <- m$cap[i]==m$cap[j]
  if(mode=="disjoint") {
    keep <- keep & m$year[i]==m$year[j] & ceiling(m$rep[i]/2)==ceiling(m$rep[j]/2)
  }
  pairs <- bind_rows(lapply(which(keep),function(k) {
    a <- i[k]
    b <- j[k]
    x <- tab[[a]]
    y <- tab[[b]]
    data.frame(study=mode,unit=unit,cap=m$cap[a],year=m$year[a],other=m$year[b],
               rep=m$rep[a],other_rep=m$rep[b],keys=length(intersect(x$keys,y$keys)),
               books=length(intersect(x$books,y$books)),
               coefficient_agreement(p[[a]],p[[b]]))
  }))
  stopifnot(nrow(pairs)==if(mode=="fit")420L else 30L,all(is.finite(pairs$rho)),
            all(pairs$keys[pairs$year!=pairs$other | mode=="disjoint"]==0),
            all(pairs$books<=pairs$keys),all(pairs$js_bits>=0 & pairs$js_bits<=1))
  list(metrics=m,pairs=pairs,ranked=ranked)
}
results <- list()
for (mode in c("fit","disjoint")) {
  tab <- load_study(mode)
  for (unit in c("word","word_pos")) {
    results[[paste(mode,unit)]] <- study(tab,mode,unit)
  }
}
combine <- function(what) bind_rows(lapply(results,"[[",what))
fits <- combine("metrics")
pairs <- combine("pairs")
terms <- combine("ranked")
ref <- read.csv("data/confirm_20261220/metrics.csv") |> filter(method=="full",year %in% years)
stopifnot(nrow(fits)==240,nrow(terms)==12000,nrow(pairs)==900,
          all(fits$pages==ref$pages[match(fits$year,ref$year)]),
          all(fits$positives==ref$positives[match(fits$year,ref$year)]))
save_table(fits,"fits")
save_table(pairs,"pairs")
nonoverlap <- filter(pairs,study=="disjoint",unit=="word") |>
  select(year,rep,other_rep,cap,shared,js_bits) |>
  tidyr::pivot_wider(names_from=cap,values_from=c(shared,js_bits)) |>
  mutate(change_js=js_bits_3000-js_bits_2000,change_shared=shared_3000-shared_2000)
stopifnot(nrow(nonoverlap)==15,!anyNA(nonoverlap))
save_table(nonoverlap,"disjoint_changes")
save_table(terms,"terms")
support <- filter(terms,study=="fit",unit=="word") |>
  group_by(year,cap,word) |>
  summarise(appearances=n(),median_rank=median(rank),mean_mass_when_listed=mean(mass),.groups="drop") |>
  arrange(year,cap,desc(appearances),median_rank,word)
save_table(support,"support")
summarise_pairs <- function(d) d |>
  summarise(n=n(),shared_keys=mean(keys),shared_books=mean(books),top50=mean(shared),
            rho=mean(rho),cosine=mean(cosine),js=mean(js_bits),
            min_js=min(js_bits),max_js=max(js_bits),.groups="drop")
between <- pairs |> filter(year!=other) |> group_by(unit,year,other,cap) |> summarise_pairs()
save_table(between,"between")
within <- pairs |> filter(year==other) |> group_by(study,unit,year,cap) |> summarise_pairs()
summary_fits <- fits |> group_by(study,unit,year,cap) |>
  summarise(ap=mean(ap),avg_entropy=mean(entropy),sd_entropy=sd(entropy),
            terms=mean(support),.groups="drop")
within <- inner_join(within,summary_fits,by=c("study","unit","year","cap"))
save_table(within,"within")
pooled <- within |> group_by(study,unit,cap) |>
  summarise(across(c(shared_keys,shared_books,top50,rho,cosine,js,ap,avg_entropy,sd_entropy,terms),mean),
            .groups="drop")
save_table(pooled,"pooled")
print(filter(pooled,unit=="word"),width=Inf)
print(filter(within,unit=="word",cap>=2000),width=Inf)
print(filter(between,unit=="word",cap>=2000),width=Inf)
