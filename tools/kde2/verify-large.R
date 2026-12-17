# Additional whole-output comparisons for the 12 mandatory cases. Run this
# separately under original and candidate KDE_LIB, then compare the digests.
library(cooltools,lib.loc=Sys.getenv("KDE_LIB"))
N <- 1e7
for (mode in 1:3) {
  set.seed(724+mode)
  x <- matrix(runif(2*N),N)
  w <- runif(N,.1,2)
  v <- switch(mode,NULL,sin(x[,1]*10),x-.5)
  mask <- if (mode==3) x[,1]>.4
  for(a in 0:3) {
    out <- kde2(x,w,if(mode==3) 256 else 512,0:1,0:1,algorithm=a,v=v,vmask=mask,nthreads=1L)
    f <- tempfile()
    saveRDS(out,f,compress=FALSE)
    cat(mode,a,unname(tools::md5sum(f)),sep=" "); cat("\n")
    unlink(f)
    rm(out)
    gc()
  }
}
