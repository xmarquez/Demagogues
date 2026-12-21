out <- "data/v3_20261220"
read <- function(name) read.csv(file.path(out,paste0(name,".csv")))
counts <- subset(read("cells"),split=="train")
grid <- read("feasibility")
stopifnot(identical(counts$year,grid$year),identical(counts$term,grid$term),
          identical(counts$A_records,grid$A_records),nrow(grid)==180)
grid <- cbind(grid,counts[setdiff(names(counts),names(grid))])
models <- read("by_decade")
stopifnot(nrow(models)==54)
page <- readLines("v3/explorer.html.in",encoding="UTF-8")
i <- grep("V3_DATA",page)
stopifnot(length(i)==1)
page[i] <- sub("V3_DATA",jsonlite::toJSON(list(grid=grid,models=models),digits=9,na="null"),page[i],fixed=TRUE)
writeLines(enc2utf8(page),file.path(out,"explorer.html"),useBytes=TRUE)
