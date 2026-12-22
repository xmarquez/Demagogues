# Post-hoc checks. Hold the original scores fixed.
out <- "data/v6_20261222"
rd <- function(k)read.csv(file.path(out,paste0(k,".csv")),fileEncoding="UTF-8",na.strings="")
write6 <- function(d,k)write.csv(d,file.path(out,paste0(k,".csv")),na="",row.names=FALSE)
p <- "exports/v6-20261222/extra"
runs <- lapply(list.files(p,"^extension-.*[.]rds$",full.names=TRUE),readRDS)
stopifnot(length(runs)==18)
scores <- do.call(rbind,lapply(runs,"[[","scores"))
sim <- do.call(rbind,lapply(runs,"[[","sim"))
a <- subset(rd("scores"),mask=="shared"&draw==1)
b <- subset(rd("similarity_draws"),draw==1)
keys <- c("year","frame","target")
cols <- c(keys,"step","lambda","cal_ap","ap","roc","hits","pages","features","train_pages","path")
test <- merge(a[cols],scores[cols],by=keys,suffixes=c("_base","_extended"))
stopifnot(nrow(test)==54,all(test$hits_base==test$hits_extended),all(test$pages_base==test$pages_extended),
          all(test$features_base==test$features_extended),all(test$train_pages_base==test$train_pages_extended),
          all(test$cal_ap_extended>=test$cal_ap_base-1e-6),all(scores$converged))
test$delta_ap <- test$ap_extended-test$ap_base
test$delta_roc <- test$roc_extended-test$roc_base
print(table(test$step_extended>35))
print(table(test$step_extended==test$path_extended))
print(aggregate(cbind(delta_ap,delta_roc)~target,test,mean))
print(range(test$delta_ap))
write6(test,"extended_penalty")
c6 <- merge(b,sim,by=c(keys,"other"),suffixes=c("_base","_extended"))
stopifnot(nrow(c6)==54)
write6(c6,"extended_similarity")
contrast <- function(d){
  v <- subset(d,target=="democracy")
  m <- merge(subset(v,other=="freedom"),subset(v,other=="liberty"),by=c("year","frame","draw"),suffixes=c("_f","_l"))
  data.frame(m[c("year","frame","draw")],cosine_gap=m$cosine_f-m$cosine_l,js_gap=m$js_bits_l-m$js_bits_f)
}
g <- contrast(rd("similarity_draws"))
sim$draw <- 1
ex <- contrast(sim)
write6(g,"proximity_gap")
print(merge(subset(g,draw==1),ex,by=c("year","frame","draw"),suffixes=c("_base","_extended")),digits=3)
# Remove the cluster marked by publisher and citation terms, then renormalise aggregate shares.
groups <- rd("groups")
stopifnot(grepl("york university",groups$terms[groups$k==6&groups$group==2],fixed=TRUE))
shares <- subset(rd("shares"),k==6 & group!=2)
s <- aggregate(share~year+frame+mode+target,shares,function(x){
  v <- x[x>0]/sum(x)
  2^(-sum(v*log2(v)))
})
names(s)[5] <- "effective"
write6(s,"omit_reference_group")
z <- rd("diversity")
a <- subset(z,target=="democracy")
print(table(subset(a,effective==ave(effective,k,mode,frame,FUN=max))$year))
print(table(subset(s,target=="democracy"&effective==ave(effective,target,mode,frame,FUN=max))$year))
