# A portable, offline view of aggregate tables. Never embed identifiers.
v2_view <- function(out,template) {
  table <- function(stem) read.csv(file.path(out,paste0(stem,".csv")),fileEncoding="UTF-8")
  perf <- subset(table("performance"),primary)
  perf <- perf[order(perf$year),]
  s <- table("support")
  key <- paste(s$engine,as.integer(s$mask),s$year,sep="-")
  terms <- lapply(split(s,key),function(d) {
    z <- head(d,20)
    z[c("word","draws","median_rank")]
  })
  payload <- jsonlite::toJSON(list(perf=perf,terms=terms,adjacent=table("adjacent"),
                                    coverage=table("coverage")),digits=7,na="null")
  stopifnot(!grepl("</",payload,fixed=TRUE))
  dest <- file.path(out,"explorer.html")
  html <- readLines(template,encoding="UTF-8")
  stopifnot(sum(html=="__DATA__")==1L)
  html[html=="__DATA__"] <- as.character(payload)
  writeLines(enc2utf8(html),dest,useBytes=TRUE)
  dest
}
