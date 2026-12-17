# Supplemental 100M density stress test. Invoke once per build and algorithm
# with the same KDE_LIB and KDE_RSS environment as the standard worker.
library(cooltools,lib.loc=Sys.getenv("KDE_LIB"))
dyn.load(Sys.getenv("KDE_RSS"))
a <- as.integer(commandArgs(TRUE)[1])
stopifnot(a %in% 0:3)
set.seed(725)
N <- 100000000L
x <- matrix(0,N,2)
w <- numeric(N)
# Chunked construction bounds setup temporaries. Half-step offset keeps
# generated positions off pixel edges and isolates the ordinary fused path.
for (start in seq.int(1L,N,by=1000000L)) {
  rows <- start:(start+999999L)
  for(j in 1:2) x[rows,j] <- (floor(runif(1e6)*2^24)+.5)/2^24
  w[rows] <- runif(1e6,.1,2)
}
run <- function() kde2(x,w,512,0:1,0:1,algorithm=a,nthreads=as.integer(commandArgs(TRUE)[2]))
invisible(run())
times <- peaks <- numeric(3)
for (i in 1:3) {
  g <- gc(reset=TRUE)
  start <- as.numeric(Sys.time())
  z <- run()
  times[i] <- as.numeric(Sys.time())-start
  peaks[i] <- sum(gc()[,match("max used",colnames(g))+1])
  if(i!=3) rm(z)
}
rss <- .Call("peak_rss")
f <- tempfile()
saveRDS(z,f,compress=FALSE)
write.csv(data.frame(algorithm=a,median_s=median(times),R_peak_MiB=max(peaks),
                     RSS_MiB=rss,md5=unname(tools::md5sum(f)),t(times)),row.names=FALSE)
