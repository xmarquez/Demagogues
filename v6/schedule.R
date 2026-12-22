source("cluster_resources.R")
con <- file("v6/resources.tsv","wb")
write.table(shared_pilot_resources(),con,quote=FALSE,sep="\t",row.names=FALSE)
close(con)
