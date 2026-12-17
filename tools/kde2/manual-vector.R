library(cooltools,lib.loc=Sys.getenv("KDE_LIB"))
dyn.load(Sys.getenv("KDE_RSS"))
set.seed(723)
x=matrix(runif(200000),100000)
a=list(x=x,n=256,xlim=0:1,ylim=0:1,nthreads=1L,algorithm="manual",w=runif(1e5,.1,2),sigma=runif(1e5,.5,4)/256,v=x-.5,vmask=x[,1]>.4)
run=function() invisible(do.call(kde2,a))
run()
times=peaks=numeric(11)
for(i in 1:11){
 g=gc(reset=TRUE)
 t=as.numeric(Sys.time())
 run()
 times[i]=(as.numeric(Sys.time())-t)*1000
 peaks[i]=sum(gc()[,match("max used",colnames(g))+1])
}
cat(commandArgs(TRUE)[1],median(times),max(peaks),.Call("peak_rss"),times,sep=",")
cat("\n")
