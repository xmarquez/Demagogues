# A paired comparison and two transfer panels. Input is aggregate CSV only.
root <- commandArgs(TRUE)[1]
if (is.na(root)) root <- "data/confirm_20261220"
d <- read.csv(file.path(root,"by_decade.csv"))
ci <- read.csv(file.path(root,"intervals.csv"),colClasses=c("character","character",rep("numeric",3)))
ci <- ci[ci$contrast=="combined",]
years <- d$year
v <- ci[match(as.character(years),ci$scope),]
stopifnot(length(years)==13,all(abs(v$estimate-d$gain)<1e-8))
ink <- "#142F40"
note <- "#455965"
green <- "#08665E"
ochre <- "#A44819"
begin <- function(file,w,h) {
  png(file.path(root,file),width=w,height=h,res=150,pointsize=11)
  par(mar=rep(0,4),family="sans",col=ink,bg="white")
  plot.new()
  plot.window(c(0,100),c(0,100),xaxs="i",yaxs="i")
}
left <- function(x,y,s,...) text(x,y,s,adj=c(0,.5),...)
begin("gains.png",1530,1160)
left(4,94,"Can a larger sample help us predict where democracy appears?",font=2,cex=1.4)
left(4,88.5,"Change in average precision on the same 200 unseen volumes per decade. Higher is better.",col=note,cex=1.05)
left(4,81.5,"DECADE",font=2,cex=.84)
text(c(18,28,39),81.5,c("BOOKS","BASELINE","LARGER"),font=2,cex=.84)
y <- seq(76,23,length.out=13)
X <- function(x) 49+43*x/.12
ticks <- seq(0,.12,.03)
text(X(ticks),81.5,format(ticks,nsmall=2),cex=.88,col=note)
rect(3,y[seq(1,13,2)]-2,97,y[seq(1,13,2)]+2,col="#F3F7F6",border=NA)
segments(X(ticks),20.8,X(ticks),78.4,col="#D8E1E1")
segments(X(0),20.8,X(0),78.4,col=ink,lwd=1.5)
left(4,y,paste0(years,"s"),font=2)
text(18,y,format(d$n,big.mark=","),col=note)
text(28,y,sprintf("%.3f",d$baseline),col=note)
text(39,y,sprintf("%.3f",d$full),font=2)
col <- ifelse(d$n==3000,green,ochre)
segments(X(v$lo),y,X(v$hi),y,col=col,lwd=2.5)
points(X(v$estimate),y,pch=ifelse(d$n==3000,16,18),cex=1.3,col=col)
segments(4,18,96,18,col="#B6C3C3")
left(4,14.6,"Baseline uses 500 training volumes and up to one negative page per positive. Larger uses up to three.",cex=.94)
left(4,10.4,"Circles mark the 3,000-volume comparison. Diamonds mark smaller pools. Lines show 95% book bootstrap intervals.",cex=.90,col=note)
left(4,5.4,"HathiTrust  /  Democracy workset  /  PPMI elastic net  /  December 2026",cex=.88,col=note)
invisible(dev.off())

tr <- read.csv(file.path(root,"transfer.csv"))
begin("transfer.png",1980,1160)
left(3,94,"How well does the vocabulary of one decade predict another?",font=2,cex=1.55)
left(3,88.5,"Read down each column. Each cell shows average precision as a percentage of the model trained in the test decade.",col=note,cex=1.03)
pal <- colorRampPalette(c("#F6F5E9","#C4E4D8","#64B3A5","#226D71","#103A50"))(101)
for (i in 1:2) {
  z <- tr[tr$method==c("full","masked")[i],]
  off <- 3+48*i-48
  left(off,80.5,c("Remove democracy","Remove the democra* family")[i],font=2,cex=1.24)
  xx <- off+6+3.12*(0:12)
  yy <- 69.5-4*(0:12)
  left(off,75,"Train / test",cex=.72,col=note)
  text(xx,75,years,cex=.76,font=2)
  left(off,yy,years,cex=.84,font=2)
  a <- xx[match(z$to,years)]
  b <- yy[match(z$from,years)]
  ix <- pmin(1,z$retained)
  rect(a-1.51,b-1.94,a+1.51,b+1.94,border=NA,col=pal[1+round(ix*100)])
  text(a,b,round(z$retained*100),cex=.8,font=ifelse(z$to==z$from,2,1),
       col=ifelse(ix>.655,"white",ink))
}
left(3,14.5,"100 matches the same-decade model. Darker cells retain more of its score. Shading stops at 100. Values can exceed 100.",col=note,cex=.99)
left(3,10,"Each model has its own vocabulary and training weights. The earliest three decades have fewer training books. Each column uses 200 test books.",col=note,cex=.91)
left(3,5,"HathiTrust  /  Democracy workset  /  PPMI elastic net  /  December 2026",col=note,cex=.89)
invisible(dev.off())

themes <- read.csv(file.path(root,"themes.csv"))
begin("themes.png",1600,1110)
left(4,94,"Two recurring neighbourhoods of democracy",font=2,cex=1.6)
left(4,88.5,"How often did the same words appear together when we asked for three, four, five, six or seven groups?",cex=1.02,col=note)
left(4,80.5,"DECADE",font=2,cex=.87)
left(17,80.5,"ATHENS AND SPARTA",font=2,col=green)
left(57,80.5,"PARTIES AND ELECTIONS",font=2,col=ochre)
left(17,76.3,"Athens, Athenians, Athenian, Sparta, Solon, Pericles",cex=.83,col=note)
left(57,76.3,"Party, parties, elections, election, electoral, voters, vote",cex=.83,col=note)
y <- seq(70,23,length.out=13)
left(4,y,paste0(years,"s"),font=2)
for (i in 1:2) {
  z <- subset(themes,theme==c("classical","electoral")[i])
  x <- 17+(i-1)*40
  main <- subset(z,mode=="filtered")
  raw <- subset(z,mode=="original")
  n <- main$settings[match(years,main$year)]
  tag <- raw$settings[match(years,raw$year)]
  for (j in 1:5) {
    a <- x+3.85*(j-1)
    rect(a,y-1.18,a+3.5,y+1.18,col=ifelse(n>=j,c(green,ochre)[i],"#E5EAE9"),border=NA)
  }
  text(x+22,y,paste0(n,"/5"),font=2)
  left(x+25.5,y,paste0(tag,"/5 unfiltered"),col=note,cex=.83)
}
segments(4,19.3,96,19.3,col="#B6C3C3")
left(4,15.2,"A setting counts if at least three listed terms appear among one group's 12 distinctive words. Bars exclude common publishing terms.",cex=.89)
left(4,10.7,"The counts measure recurrence across model settings. A zero does not imply that a decade lacks these words or ideas.",col=note,cex=.92)
left(4,5,"HathiTrust  /  Democracy workset  /  Exploratory volume clusters  /  December 2026",col=note,cex=.89)
invisible(dev.off())
