# Standalone pilot explorer, only aggregate results.
if(.Platform$OS.type=="windows")invisible(Sys.setlocale("LC_CTYPE",".UTF-8"))
dir6 <- "data/v6_20261222"
load6 <- function(k)read.csv(file.path(dir6,paste0(k,".csv")),fileEncoding="UTF-8",na.strings="")
keys <- c("design","performance","similarity","transfer","diversity","shares","groups","stability")
payload <- setNames(lapply(keys,load6),keys)
s <- load6("support")
s <- subset(s,mask=="pair")
payload$leaders <- lapply(split(s,paste(s$frame,s$year,s$target,s$other)),function(z)head(z[c("word","draws","median_rank")],12))
data6 <- as.character(jsonlite::toJSON(payload,digits=8,dataframe="rows",na="null"))
stopifnot(length(payload$leaders)>0,length(payload$leaders)<=108,!grepl("</|/nfs/scratch|\\\"htid\\\"|\\\"bib\\\"",data6))
template <- readLines("v6/page.html.in",encoding="UTF-8")
for(key in c("STYLE","DATA","SCRIPT")){
  idx <- which(template==paste0("__",key,"__"))
  stopifnot(length(idx)==1)
  template[idx] <- switch(key,DATA=data6,SCRIPT=paste(readLines("v6/site.js",encoding="UTF-8"),collapse="\n"),
    STYLE=paste(readLines("v4/site.css",encoding="UTF-8"),collapse="\n"))
}
writeLines(enc2utf8(template),file.path(dir6,"index.html"),useBytes=TRUE)
