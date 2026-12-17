# Differential checks against 9104063 in a separate temporary library.
library(cooltools,lib.loc=Sys.getenv("KDE_LIB"))
set.seed(724)
n <- 8000L
cloud <- matrix(runif(2*n),n)
weights <- runif(n)
for (kind in c("plain","cropped","boundary","constant","wide","parallel")) {
  x <- cloud
  if (kind=="boundary") x[1:4,] <- rbind(c(0,0),c(.5,.5),c(1,1),c(.25,.75))
  if (kind=="cropped") x <- x*2-.5
  if (kind=="wide") x <- cbind(x,weights)
  for (a in 0:5) for (weighted in c(FALSE,TRUE)) {
    w <- if (weighted) switch(kind,constant=rep(2,n),wide=weights^16,weights)
    out <- kde2(x,w,n=64,xlim=0:1,ylim=0:1,algorithm=a,
                nthreads=if(kind=="parallel") 4 else 1,
                probability=kind=="cropped",sigma=if(a==5) .005+weights*.02)
    f <- tempfile()
    saveRDS(out,f,compress=FALSE)
    cat(kind,a,weighted,unname(tools::md5sum(f)),sep=" ")
    cat("\n")
    unlink(f)
  }
}
