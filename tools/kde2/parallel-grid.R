# Supplemental density sweep, invoked in a fresh process for each case.
library(cooltools,lib.loc=Sys.getenv("KDE_LIB"))
dyn.load(Sys.getenv("KDE_RSS"))
args <- as.integer(commandArgs(TRUE))
a <- args[1]
n <- args[2]
nt <- args[3]
N <- args[4]
set.seed(725)
x <- matrix(runif(2*N),N)
w <- runif(N,.1,2)
if (args[5]==1L) x <- .42+.04*x
if (args[5]==2L) w <- NULL
if (args[5]==3L) w[] <- 1
if (args[5]==4L) x <- rbind(x[-1,],c(.5,.5))
run <- function() kde2(x,w,n,0:1,0:1,algorithm=a,nthreads=nt)
f <- tempfile()
saveRDS(run(),f,compress=FALSE)
times <- peaks <- numeric(5)
for(k in 1:5) {
  g <- gc(reset=TRUE)
  start <- as.numeric(Sys.time())
  invisible(run())
  times[k] <- (as.numeric(Sys.time())-start)*1000
  peaks[k] <- sum(gc()[,match("max used",colnames(g))+1])
}
cat(a,n,nt,N,unname(tools::md5sum(f)),median(times),max(peaks),.Call("peak_rss"),times,sep=",")
cat("\n")
