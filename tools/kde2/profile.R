library(cooltools,lib.loc=Sys.getenv("KDE_LIB"))
N <- 1e7
set.seed(726)
x <- matrix(runif(2*N),N)
w <- runif(N,.1,2)
v <- sin(x[,1]*10)
vec <- x-.5
mask <- x[,1]>.4
invisible(loadNamespace("EBImage"))
for(n in c(256,512)) for(a in c(0,3)) for(mode in c("density","scalar","vector")) {
  f <- tempfile()
  gc()
  Rprof(f,interval=.005)
  t <- proc.time()[3]
  invisible(kde2(x,w,n,0:1,0:1,algorithm=a,nthreads=1,
                 v=switch(mode,scalar=v,vector=vec),vmask=if(mode=="vector") mask))
  elapsed <- proc.time()[3]-t
  Rprof(NULL)
  cat(n,a,mode,elapsed,"seconds\n")
  print(head(summaryRprof(f)$by.self,10))
}
