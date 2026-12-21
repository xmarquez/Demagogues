# Regenerate figures from publication tables alone.
root <- "data/stability_20261220"
read_tab <- function(name) read.csv(file.path(root,paste0(name,".csv")))
ink <- "#153143"
note <- "#445966"
line <- "#D8E3E1"
dark <- "#09645F"
rust <- "#A34418"
begin <- function(file,h) {
  png(file.path(root,file),width=1560,height=h,res=155,pointsize=11)
  par(mar=c(0,0,0,0),family="sans",col=ink,bg="white")
  plot.new()
  plot.window(c(0,100),c(0,100),xaxs="i",yaxs="i")
}
left <- function(x,y,s,...) text(x,y,s,adj=c(0,.5),...)
a <- read_tab("comparison")
begin("precision.png",1050)
left(4,94,"How much do 1,000 extra training books improve prediction?",font=2,cex=1.4)
left(4,88,"Average precision on the same 200 test books per decade, with up to three negatives per positive in training.",col=note)
left(4,80.5,"DECADE",font=2,cex=.84)
text(c(18,28),80.5,c("2,000","3,000"),font=2,cex=.84)
left(38,81,"CHANGE IN AVERAGE PRECISION",font=2,cex=.84)
X <- function(x) 39+(x+.015)*54/.04
tick <- seq(-.01,.02,.005)
text(X(tick),76,sprintf("%.3f",tick),cex=.8,col=note)
y <- c(seq(70,25,length.out=10),17)
rect(3,14,97,20,col="#E7F3F1",border=NA)
segments(X(tick),14,X(tick),73,col=line)
segments(X(0),14,X(0),73,col=ink,lwd=1.5)
left(4,y,c(paste0(a$decade[1:10],"s"),"Mean"),font=2)
text(18,y,sprintf("%.4f",a$ap_2000),col=note)
text(28,y,sprintf("%.4f",a$ap_3000),font=2)
segments(X(a$lo),y,X(a$hi),y,col=dark,lwd=2.6)
points(X(a$gain),y,pch=c(rep(16,10),18),col=dark,cex=1.2)
left(4,8,"Bars show 95% paired bootstrap intervals across test books, conditional on the training and calibration draws.",col=note,cex=.91)
left(4,4,"The mean weights decades equally. Decade-specific intervals are descriptive.",col=note,cex=.91)
dev.off()
if (!file.exists(file.path(root,"within.csv"))) quit(save="no")
d <- subset(read_tab("within"),unit=="word")
years <- c(1860,1940,1990)
begin("stability.png",1090)
left(4,94,"How much of a conceptual neighbourhood reappears?",font=2,cex=1.43)
left(4,88,"Mean agreement between two training samples from the same decade. Each model uses the same calibration books.",col=note,cex=.96)
for (j in 1:2) {
  x0 <- c(5,53)[j]
  left(x0,79,c("Shared words among the top 50","Jensen-Shannon divergence in bits")[j],font=2,cex=1.1)
  left(x0,74,c("Higher means more words recur","Lower means more similar weight distributions")[j],col=note,cex=.86)
  key <- c("top50","js")[j]
  ticks <- pretty(range(d[[key]]),n=5)
  ymax <- max(ticks)
  ymin <- min(ticks)
  Y <- function(v) 26+(v-ymin)*42/(ymax-ymin)
  X <- function(v) x0+5+(v-500)*26/2500
  segments(X(500),Y(ticks),X(3000),Y(ticks),col=line)
  text(x0+4,Y(ticks),format(ticks),adj=c(1,.5),cex=.8,col=note)
  text(X(c(500,1000,2000,3000)),22,c("500","1,000","2,000","3,000"),cex=.83,col=note)
  cols <- c(dark,rust,"#5151A0")
  for (i in 1:3) {
    for (k in 1:2) {
      z <- d[d$year==years[i] & d$study==c("fit","disjoint")[k],]
      z <- z[order(z$cap),]
      lines(X(z$cap),Y(z[[key]]),col=cols[i],lty=k,lwd=2.4)
      points(X(z$cap),Y(z[[key]]),col=cols[i],pch=c(16,0)[k],cex=1.15,lwd=2)
    }
  }
  text(X(1750),17,"Training volume cap",col=note,cex=.86)
}
for (i in 1:3) {
  left(5+(i-1)*11,10,paste0(years[i],"s"),font=2,col=cols[i])
}
points(c(42,67),c(10,10),pch=c(16,0),cex=1.2,lwd=2)
left(44,10,"Overlapping draws",cex=.9)
left(69,10,"Disjoint pairs",cex=.9)
left(5,4.5,"Solid lines average ten pairs. Dashed lines average five pairs with no shared bibliographic records.",cex=.89,col=note)
dev.off()

b <- read_tab("support")
begin("recurrence.png",1280)
left(4,94,"Which words keep returning to the top 50?",font=2,cex=1.48)
left(4,89,"Each cell counts how many of five samples placed a word among the leading predictors of democracy.",col=note)
palette <- c("#F0F4F4","#D5E9E5","#A4D6CD","#63B3A7","#217D74","#07534F")
caps <- c(500,1000,2000,3000)
words <- c("democratic","aristocracy","athenian","people","party","republic","monarchy",
           "equality","liberty","freedom","dictatorship","fascism","arsenal","representative","participatory")
y <- 73-4.03*(seq_along(words)-1)
left(4,y,words)
for (i in 1:3) {
  X <- 23+26*(i-1)+5.9*(0:3)
  z <- b[b$year==years[i],]
  text(mean(X),83,paste0(years[i],"s"),font=2,cex=1.1)
  text(X,78,c("500","1,000","2,000","3,000"),col=note,cex=.85)
  for (r in seq_along(words)) {
    v <- z[z$word==words[r],]
    score <- v$appearances[match(caps,v$cap)]
    score[is.na(score)] <- 0
    rect(X-2.84,y[r]-1.87,X+2.84,y[r]+1.87,col=palette[score+1L],border=NA)
    text(X,y[r],score,col=ifelse(score>=4,"white",ink),font=2,cex=.86)
  }
}
left(4,9.6,"Columns give the training volume cap. These examples were selected after inspecting the results.",cex=.94,col=note)
left(4,5,"A zero means the word never reached the top 50 in five draws. It may still occur frequently in the books.",cex=.94,col=note)
dev.off()
