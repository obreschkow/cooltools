# Differential probes for coordinates on either side of density cell edges.
library(cooltools,lib.loc=Sys.getenv("KDE_LIB"))
set.seed(170)
for (n in c(32,53)) {
  x <- matrix(runif(40000),ncol=2)
  w <- runif(nrow(x))
  for (offset in c(0,0.9e-10,1.1e-10,-0.9e-10,-1.1e-10)) {
    x[1:n,1] <- (seq_len(n)+offset)/n
    for (a in 0:3) {
      z <- kde2(x,w,n,0:1,0:1,algorithm=a,nthreads=1)
      f <- tempfile()
      saveRDS(z,f,compress=FALSE)
      cat(n,a,offset,unname(tools::md5sum(f)),sep=" ")
      cat("\n")
      unlink(f)
    }
  }
}
