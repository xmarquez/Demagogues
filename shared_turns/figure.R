# Rscript --vanilla shared_turns/figure.R. Only needs the aggregate CSVs.
library(grid)
path <- "data/shared_turns_20261222"
d <- subset(read.csv(file.path(path,"baseline_transfer.csv")),scope=="all")
g <- subset(read.csv(file.path(path,"groups.csv")),mask=="shared" & frame=="intersection")
stopifnot(identical(d$year,seq(1900L,1950L,10L)),all(g$change>0),nrow(g)==6)
plot_turns <- function(){
  ink <- "#162e3b"
  muted <- "#495f6a"
  teal <- "#007266"
  orange <- "#b34a16"
  light <- "#d8e0df"
  base <- if(.Platform$OS.type=="windows") "Segoe UI" else "sans"
  serif <- if(.Platform$OS.type=="windows") "Georgia" else "serif"
  grid.newpage()
  pushViewport(viewport(xscale=c(0,1000),yscale=c(950,0)))
  on.exit(popViewport())
  tx <- function(x,y,s,size=11,col=ink,bold=FALSE,just="left",family=base)
    grid.text(s,x,y,just=just,default.units="native",gp=gpar(col=col,fontsize=size,fontfamily=family,
      fontface=if(bold)"bold" else "plain"))
  line <- function(x,y,x2,y2,col=light,lw=1,lty=1)
    grid.segments(x,y,x2,y2,default.units="native",gp=gpar(col=col,lwd=lw,lty=lty,lineend="butt"))
  box <- function(x,y,w,h,col)
    grid.rect(x,y,w,h,just=c("left","bottom"),default.units="native",gp=gpar(col=NA,fill=col))
  mark <- function(x,y,col,dot=TRUE)
    grid.points(x,y,pch=if(dot)21 else 22,size=unit(3,"mm"),default.units="native",gp=gpar(col=col,fill=col))
  tx(52,37,"SHARED BOOKS     /     1900\u20131959",10,teal,TRUE)
  tx(52,83,"When does freedom predict democracy better?",22,ink,TRUE,family=serif)
  tx(52,126,"All three searches  \u00b7  Five elastic-net draws per decade  \u00b7  The three noun spellings hidden",11,muted)
  line(52,155,945,155,ink)
  tx(52,188,"1    Which words account for the shift in predictive vocabulary?",14,ink,TRUE)
  tx(52,222,"Increase in the gap favouring freedom from the preceding decade, in bits",11,muted)
  cols <- c(war="#8e3b24",formula="#b46a0b",other="#27597c")
  for(i in 1:3){
    x <- c(184,383,679)[i]
    box(x,255,13,13,cols[i])
    tx(x+21,262,c("War list","Political expressions list","Other words")[i],10)
  }
  for(i in 1:2){
    k <- c(1910,1940)[i]
    a <- g[g$year==k,]
    v <- a$change[match(names(cols),a$group)]
    y <- c(290,350)[i]
    x <- 184
    tx(53,y+21,paste0(k,"s"),12,ink,TRUE)
    for(j in 1:3) {
      width <- 660*v[j]/.06
      box(x,y,width,42,cols[j])
      if(width>35)tx(x+width/2,y+21,sprintf("%.0f%%",100*v[j]/sum(v)),10,"white",TRUE,"centre")
      x <- x+width
    }
    tx(x+11,y+21,sprintf("+%.4f",sum(v)),11,ink,TRUE)
  }
  tx(52,420,"War terms account for 3% of the 1910s increase and 17% of the 1940s increase. Shares reflect net word contributions.",9.6,muted)
  line(52,453,945,453,ink)
  tx(52,488,"2    Which model ranks democracy pages higher?",14,ink,TRUE)
  tx(52,522,"ROC AUC of the freedom model minus ROC AUC of the liberty model",11,muted)
  mark(190,560,orange,FALSE)
  tx(205,560,"All pages pooled",10)
  mark(419,560,teal)
  tx(434,560,"Mean within books, with 95% book bootstrap intervals",10)
  tx(940,560,"Eligible",9,muted,TRUE,just="right")
  scale <- function(x)184+(x+.05)*645/.13
  for(x in seq(-.04,.08,by=.02)){
    line(scale(x),586,scale(x),842,if(abs(x)<1e-6) ink else light,if(abs(x)<1e-6)1.8 else 1)
    tx(scale(x),863,if(abs(x)<1e-6)"0" else sprintf("%+.02f",x),9,muted,just="centre")
  }
  for(i in 1:nrow(d)){
    y <- 607+(i-1)*43
    a <- d[i,]
    tx(53,y,paste0(a$year,"s"),11,ink,a$year %in% c(1910,1940))
    line(scale(a$within_lo),y+6,scale(a$within_hi),y+6,teal,2)
    mark(scale(a$within_gap),y+6,teal)
    mark(scale(a$gap),y-6,orange,FALSE)
    tx(940,y,paste(a$eligible,"books"),9,muted,just="right")
  }
  tx(52,908,"Negative values favour liberty. Intervals resample eligible test books while keeping all five fitted models per noun fixed.",9.6,muted)
}
ragg::agg_png(file.path(path,"shifts.png"),width=1600,height=1520,res=144,background="white")
plot_turns()
invisible(dev.off())
