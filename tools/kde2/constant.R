# Run separately in each trial library. Compare the full serialized output.
library(cooltools,lib.loc=Sys.getenv("KDE_LIB"))
dyn.load(Sys.getenv("KDE_RSS"))
set.seed(725)
x <- matrix(runif(2000),ncol=2)
x[1,] <- .5
for (a in list("manual",5L,5)) for (s in c(0,.01,.3)) {
  for (w in list(NULL,runif(nrow(x)))) {
    f <- function(b) kde2(x,w,64,c(.1,.9),0:1,algorithm=a,sigma=b,nthreads=1)
    stopifnot(identical(f(s),f(rep(s,nrow(x))),num.eq=FALSE))
  }
}
set.seed(725)
x <- matrix(runif(2e7),ncol=2)
w <- runif(nrow(x),.1,2)
run <- function() kde2(x,w,512,0:1,0:1,algorithm=5,sigma=1/512,nthreads=1)
path <- tempfile()
saveRDS(run(),path,compress=FALSE)
t <- peaks <- numeric(5)
for (i in 1:5) {
  g <- gc(reset=TRUE)
  start <- as.numeric(Sys.time())
  invisible(run())
  t[i] <- (as.numeric(Sys.time())-start)*1000
  peaks[i] <- sum(gc()[,match("max used",colnames(g))+1])
}
cat(unname(tools::md5sum(path)),median(t),max(peaks),.Call("peak_rss"),t,sep=",")
cat("\n")
