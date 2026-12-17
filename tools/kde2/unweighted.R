library(cooltools,lib.loc=Sys.getenv("KDE_LIB"))
dyn.load(Sys.getenv("KDE_RSS"))
set.seed(725)
x <- matrix(runif(2e7),ncol=2)
a <- as.integer(commandArgs(TRUE)[1])
threads <- as.integer(commandArgs(TRUE)[2])
run <- function() kde2(x,n=512,xlim=0:1,ylim=0:1,algorithm=a,nthreads=threads)
f <- tempfile()
saveRDS(run(),f,compress=FALSE)
times <- peaks <- numeric(5)
for (k in 1:5) {
  g <- gc(reset=TRUE)
  start <- as.numeric(Sys.time())
  invisible(run())
  times[k] <- as.numeric(Sys.time())-start
  peaks[k] <- sum(gc()[,match("max used",colnames(g))+1])
}
cat(a,threads,unname(tools::md5sum(f)),median(times),max(peaks),.Call("peak_rss"),times,sep=",")
cat("\n")
