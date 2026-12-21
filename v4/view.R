# Portable website. All names and values here are aggregates.
if (.Platform$OS.type=="windows") invisible(Sys.setlocale("LC_CTYPE",".UTF-8"))
out <- "data/v4_20261221"
read <- function(x)read.csv(file.path(out,paste0(x,".csv")),fileEncoding="UTF-8",na.strings="")
pack <- function(d,key,fields) {
  lapply(split(d[fields],key),function(z) unname(lapply(z,unname)))
}
cw <- rbind(transform(read("context_words"),mask="exact"),transform(read("masked_words"),mask="family"))
c <- rbind(transform(read("conditional"),mask="exact"),transform(read("masked"),mask="family"))
multi <- identical(commandArgs(TRUE),"concepts")
if(multi) out <- "data/v5_20261221"
m <- read("performance")
r <- read("support")
if(!multi){
  m$target <- "democracy"
  r$target <- "democracy"
}
stopifnot(!anyDuplicated(m[c("target","year","tag")]),all(r$target!=r$word),sum(m$target=="democracy")==128,nrow(c)==472,nrow(cw)>0,all(is.finite(m$ap)))
payload <- list(models=m,words=pack(r,paste(r$target,r$year,r$tag,r$pos),c("word","draws","median_rank","mass")),
                context=c,terms=pack(cw,paste(cw$mask,cw$year,cw$term,cw$kind),c("word","weight")))
json <- jsonlite::toJSON(payload,digits=8,na="null",dataframe="rows")
stopifnot(!grepl("</",json,fixed=TRUE))
template <- readLines("v4/page.html.in",encoding="UTF-8")
for (key in c("DATA","SCRIPT","STYLE")) {
  idx <- which(template==paste0("__",key,"__"))
  stopifnot(length(idx)==1)
  template[idx] <- switch(key,DATA=as.character(json),SCRIPT=paste(readLines("v4/site.js",encoding="UTF-8"),collapse="\n"),
                          STYLE=paste(readLines("v4/site.css",encoding="UTF-8"),collapse="\n"))
}
writeLines(enc2utf8(template),file.path(out,"index.html"),useBytes=TRUE)
