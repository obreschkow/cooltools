root <- "tools/kde2/"
x <- read.csv(paste0(root,"results/vector-pairs.csv"))
key <- function(d) paste(d$algorithm,d$scenario,d$mask)
y <- read.csv(paste0(root,"results/vector-reverse.csv"))
stopifnot(nrow(y)==20)
samples <- paste0("X",1:5)
for(i in seq_len(nrow(y))) {
  j <- which(x$build==y$build[i] & key(x)==key(y)[i])
  stopifnot(length(j)==1)
  x$median_ms[j] <- median(c(unlist(x[j,samples]),unlist(y[i,samples])))
  for (nm in c("R_peak_MiB","RSS_MiB")) x[j,nm] <- max(x[j,nm],y[i,nm])
}
a <- subset(x,build=="7179c4d")
z <- subset(x,build=="ceb0aea")
z <- z[match(key(a),key(z)),]
stopifnot(nrow(a)==20,!anyDuplicated(key(a)),all(a[2:9]==z[2:9]))
out <- data.frame(a[2:9],old_ms=a$median_ms,new_ms=z$median_ms,
                  speedup=a$median_ms/z$median_ms,
                  heap_saved_MiB=a$R_peak_MiB-z$R_peak_MiB,
                  RSS_saved_MiB=a$RSS_MiB-z$RSS_MiB)
write.csv(out,paste0(root,"results/vector-summary.csv"),row.names=FALSE)
draw <- function() {
  par(mar=rep(0,4),xaxs="i",yaxs="i",family="sans",bg="white",ps=12)
  plot.new(); plot.window(c(0,1400),c(930,0))
  ink <- "#112E40"; muted <- "#486172"; teal <- "#00786F"
  txt <- function(x,y,s,sz=1,col=ink,b=FALSE,adj=0)
    text(x,y,s,cex=sz,col=col,font=if(b)2 else 1,adj=c(adj,.5))
  block <- function(x,y,w,h,c) rect(x,y,x+w,y+h,col=c,border=NA)
  block(0,0,1400,103,ink)
  txt(34,29,"COOLTOOLS    /    kde2()     +     TWO-COMPONENT VECTOR FIELD",.9,"#86DED1",TRUE)
  txt(34,70,"Vector transport with and without a mask",1.85,"white",TRUE)
  txt(1364,48,"256² grid    /    weighted    /    one thread",1.02,"white",TRUE,1)
  for(k in 0:1) {
    l <- 205+595*k
    txt(l,143,c("Unmasked","Masked")[k+1],1.35,ink,TRUE)
    txt(l+565,143,c("All particles","vmask = x[,1] > 0.4")[k+1],.97,muted,FALSE,1)
    for(t in seq(0,1000,250)) txt(l+t*.36,180,t,.82,muted,FALSE,.5)
    txt(l+476,180,"Old / new ms",.86,muted,TRUE,1)
    txt(l+565,180,"Speedup",.86,muted,TRUE,1)
  }
  y <- 199
  for(j in 1:10) {
    if(j %in% c(1,7)) {
      block(32,y,1336,32,"#E4EDF3")
      txt(43,y+16,if(j==1)"100,000 PARTICLES" else "10,000,000 PARTICLES",.9,ink,TRUE)
      y <- y+35
    }
    txt(40,y+26,paste((j-1)%%6,c("Histogram","Gaussian","Local","Regional","KNN","Manual")[(j-1)%%6+1]),1,ink,TRUE)
    for(k in 0:1) {
      l <- 205+595*k
      r <- out[2*j-1+k,]
      stopifnot(r$mask==c("no","yes")[k+1])
      for(t in seq(0,1000,250)) block(l+t*.36,y,1,54,"#E0E8EC")
      block(l,y+11,r$old_ms*.36,12,"#A8BBC8")
      block(l,y+27,r$new_ms*.36,12,teal)
      txt(l+476,y+26,sprintf("%.1f / %.1f",r$old_ms,r$new_ms),.88,ink,FALSE,1)
      txt(l+565,y+26,sprintf("%.2fx",r$speedup),1.02,if(r$speedup<.95)"#A13C1B" else if(r$speedup>1.05) teal else muted,TRUE,1)
    }
    y <- y+54
  }
  block(34,840,24,13,"#A8BBC8"); txt(68,846,"7179c4d rerun",.95,ink,TRUE)
  block(270,840,24,13,teal); txt(304,846,"ceb0aea rerun",.95,ink,TRUE)
  txt(1365,846,"Shorter bars are faster. Ratios below 1 indicate a slowdown.",.97,muted,FALSE,1)
  txt(34,891,"Medians of five calls per build, or ten for algorithms 1-5 at 100,000 after reversing build order. Masked runs also compute the full field.",.93,muted)
}
pdf(paste0(root,"vector-transport.pdf"),width=14,height=9.3)
draw()
invisible(dev.off())
if(requireNamespace("ragg",quietly=TRUE)) ragg::agg_png(paste0(root,"vector-transport.png"),width=2800,height=1860,res=200) else
png(paste0(root,"vector-transport.png"),width=2800,height=1860,res=200)
draw()
invisible(dev.off())
