# Screen on calibration AP alone, averaging the six periods equally.
base <- "exports/v3-20261220"
out <- "data/v3_20261220"
collect <- function(mode) {
  f <- file.path(base,"checks",sprintf("%s-%02d.rds",mode,0:29))
  stopifnot(all(file.exists(f)))
  lapply(f,readRDS)
}
select_settings <- function(mode) {
  s <- do.call(rbind,collect(mode))
  keys <- setdiff(names(s),c("year","best","ap"))
  stopifnot(!anyDuplicated(s[c("year",keys)]),all(is.finite(s$ap)),
            nrow(s)==if(mode=="screenX")180 else 480)
  tab <- aggregate(s["ap"],s[keys],mean)
  stopifnot(nrow(tab)*6==nrow(s))
  tab <- tab[order(-tab$ap),]
  write.csv(s,file.path(out,paste0(mode,".csv")),row.names=FALSE)
  print(head(tab,6))
  if(mode=="screenX") {
    # If the original tree wins, retain the best distinct alternative too.
    writeLines(as.character(tab$i[tab$i!=1][1]),file.path(base,"winner.txt"))
  } else {
    write.csv(tab[!duplicated(tab$type),],file.path(base,"svm.csv"),row.names=FALSE)
  }
}
for (mode in commandArgs(TRUE)) select_settings(mode)
