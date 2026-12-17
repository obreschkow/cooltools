library(cooltools,lib.loc=Sys.getenv("KDE_LIB"))
set.seed(725)
x <- matrix(runif(2e7),ncol=2)
w <- runif(1e7,.1,2)
for(a in c(0,3)) {
  f <- tempfile()
  gc()
  Rprof(f,interval=.005,memory.profiling=TRUE)
  for(i in 1:3) invisible(kde2(x,w,512,0:1,0:1,algorithm=a,nthreads=1))
  Rprof(NULL)
  cat("Algorithm",a,"\n")
  print(head(summaryRprof(f,memory="both")$by.total,10))
}
