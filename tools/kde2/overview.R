# From the package root, run Rscript tools/kde2/overview.R
root <- "tools/kde2/"
ref <- read.csv(paste0(root,"baseline.csv"))
cur <- read.csv(paste0(root,"results/ceb0aea.csv"))
stopifnot(nrow(cur)==48,identical(ref[1:7],cur[1:7]))
again <- read.csv(paste0(root,"results/7179c4d-repeat.csv"))
stopifnot(identical(ref[1:7],again[1:7]))
sc <- c("small","dense","sparse","large","density10m","scalar","scalar10m","vector","vector10m")
alg <- unique(ref$algorithm)
d <- data.frame(ref[1:7],baseline_ms=ref$median_ms,current_ms=cur$median_ms,
                speedup=ref$median_ms/cur$median_ms,
                baseline_heap=ref$R_peak_MiB,current_heap=cur$R_peak_MiB,
                heap_saved=ref$R_peak_MiB-cur$R_peak_MiB,
                baseline_RSS=ref$RSS_MiB,current_RSS=cur$RSS_MiB,
                RSS_saved=ref$RSS_MiB-cur$RSS_MiB,
                repeat_original_ms=again$median_ms,repeat_speedup=again$median_ms/cur$median_ms,
                repeat_original_heap=again$R_peak_MiB,repeat_original_RSS=again$RSS_MiB)
write.csv(d,paste0(root,"results/overview.csv"),row.names=FALSE)
ink <- "#112E40"; muted <- "#486172"
fmt <- function(x) ifelse(x<1,sprintf("%.3f",x),ifelse(x<10,sprintf("%.2f",x),
                        ifelse(x<100,sprintf("%.1f",x),format(round(x),trim=TRUE,big.mark=","))))
draw <- function(page) {
  par(mar=rep(0,4),xaxs="i",yaxs="i",family="sans",bg="white",ps=12)
  plot.new(); plot.window(c(0,1400),c(1000,0))
  boxfill <- function(x,y,w,h,c) rect(x,y,x+w,y+h,col=c,border=NA)
  txt <- function(x,y,s,size=1,col=ink,bold=FALSE,adj=0)
    text(x,y,s,adj=c(adj,.5),cex=size,col=col,font=if(bold) 2 else 1)
  speed <- page %in% c(1,4)
  old <- list(d$baseline_ms,d$baseline_heap,d$baseline_RSS,again$median_ms)[[page]]
  new <- list(d$current_ms,d$current_heap,d$current_RSS,d$current_ms)[[page]]
  value <- if(speed) old/new else 100*(old-new)/old
  boxfill(0,0,1400,111,ink)
  txt(34,29,"COOLTOOLS    /    kde2()     +     48 REFERENCE CASES",.9,"#86DED1",TRUE)
  txt(34,74,c("Runtime speedup","Peak R heap savings","Peak process memory savings","Runtime with a fresh baseline")[page],2.05,"white",TRUE)
  txt(1364,36,"7179c4d   to   ceb0aea",1.1,"white",TRUE,1)
  txt(1364,76,c("Median of five timed calls per case","Maximum R heap across five timed calls","Process high-water mark including native allocations","Original build rerun alongside the current build")[page],.97,"#C3D9E5",FALSE,1)
  txt(34,140,if(speed) "Speedup = original time / current time" else "Savings = reduction relative to original peak",1,ink,TRUE)
  txt(34,166,if(speed) "Original and current times in milliseconds" else "Original and current peaks in MiB",.9,muted)
  cols <- c("#F6D9C3","#EDF1F3","#C2E9DF","#69C7B7","#148478","#085462")
  keys <- if(speed) c("<0.95x","~1x","1.05-1.5x","1.5-2x","2-3x","3x +") else c("Higher","~0%","1-5%","5-10%","10-20%","20% +")
  for(i in 1:6) {
    xx <- 605+(i-1)*127
    boxfill(xx,130,123,41,cols[i])
    txt(xx+61,150,keys[i],.88,if(i>=5)"white" else ink,TRUE,.5)
  }
  txt(34,205,"PARTICLES",.85,muted,TRUE)
  txt(175,205,"GRID   /   INPUT",.85,muted,TRUE)
  centers <- 447+seq(0,5)*167
  for(i in 1:6) txt(centers[i],205,paste(i-1,c("Histogram","Gaussian","Local","Regional","KNN","Manual")[i]),1.02,ink,TRUE,.5)
  y <- 224
  for(j in 1:9) {
    if(j %in% c(1,6,8)) {
      k <- match(j,c(1,6,8))
      boxfill(32,y,1336,32,"#E4EDF3")
      txt(44,y+16,c("DENSITY     /     v = NULL","SCALAR FIELD     /     v = numeric vector","MASKED VECTOR TRANSPORT     /     v = two-column matrix")[k],.88,ink,TRUE)
      y <- y+35
    }
    ids <- which(d$scenario==sc[j]); r <- d[ids[1],]
    txt(38,y+29,format(r$N,big.mark=",",scientific=FALSE),1.05,ink,TRUE)
    txt(175,y+18,paste0(r$n,"²   ",if(r$distribution=="clusters") "Clusters" else "Uniform"),.94)
    txt(175,y+40,if(r$weighted)"Weighted" else "Unweighted",.83,muted)
    for(i in 1:6) {
      h <- ids[match(alg[i],d$algorithm[ids])]
      x <- centers[i]
      if(is.na(h)) {
        boxfill(x-81,y,162,58,"#F7F8FA")
        txt(x,y+29,"Not in suite",.86,muted,FALSE,.5)
        next
      }
      v <- value[h]
      level <- findInterval(v,if(speed)c(.95,1.05,1.5,2,3) else c(-1,1,5,10,20))+1
      boxfill(x-81,y,162,58,cols[level])
      txt(x,y+19,if(speed) sprintf("%.2fx",v) else sprintf("%+.1f%%",if(abs(v)<.05) 0 else v),1.22,if(level>4)"white" else ink,TRUE,.5)
      pair <- if(speed) paste(fmt(old[h]),"to",fmt(new[h])) else sprintf("%.1f to %.1f",old[h],new[h])
      txt(x,y+43,pair,.81,if(level>4)"white" else ink,FALSE,.5)
    }
    y <- y+62
  }
  boxfill(32,906,1336,1,"#C1D2DA")
  txt(34,931,"One thread throughout. Fixed seeds, automatic smoothing backend and a fresh R process per case.",.94,ink,TRUE)
  txt(34,961,if(speed) "Grey indicates a change within 5%. Orange indicates a slower run. The 10 million particle cases cover algorithms 0-3 only." else "Grey indicates a change within 1%. Orange indicates increased memory. Peak RSS includes R, C++ and loaded libraries.",.9,muted)
  txt(1364,948,paste(page,"/ 4"),1,muted,TRUE,1)
}
pdf(paste0(root,"overview.pdf"),width=14,height=10,useDingbats=FALSE)
for(p in 1:4) draw(p)
invisible(dev.off())
for(p in 1:4) {
  path <- paste0(root,c("runtime","heap","rss-peak","runtime-repeat")[p],".png")
  if(requireNamespace("ragg",quietly=TRUE)) ragg::agg_png(path,width=2800,height=2000,res=200)
  else png(path,width=2800,height=2000,res=200)
  draw(p)
  invisible(dev.off())
}
