# One fresh process per mask/algorithm. Same inputs as vector-bench.R.
args <- commandArgs(TRUE)
if(!length(args)) {
  for(a in 0:3) for(m in 0:1) {
    stopifnot(system2(file.path(R.home("bin"),"Rscript"),
      c("--vanilla","tools/kde2/vector-focus.R",a,m))==0)
  }
} else {
  library(cooltools,lib.loc=Sys.getenv("KDE_LIB"))
  dyn.load(Sys.getenv("KDE_RSS"))
  set.seed(727)
  n <- 1e7
  a <- as.integer(args[1])
  m <- as.integer(args[2])
  x <- matrix(runif(2*n),n)
  w <- runif(n,.1,2)
  v <- x-.5
  if(m) mask <- x[,1]>.4
  run <- function() kde2(x,w,256,0:1,0:1,algorithm=a,v=v,vmask=if(m) mask,nthreads=1L)
  f <- tempfile()
  saveRDS(run(),f,compress=FALSE)
  times <- peaks <- numeric(5)
  for(i in 1:5) {
    g <- gc(reset=TRUE)
    start <- as.numeric(Sys.time())
    invisible(run())
    times[i] <- (as.numeric(Sys.time())-start)*1000
    peaks[i] <- sum(gc()[,match("max used",colnames(g))+1])
  }
  cat(a,m,unname(tools::md5sum(f)),median(times),max(peaks),.Call("peak_rss"),times,sep=",")
  cat("\n")
}
