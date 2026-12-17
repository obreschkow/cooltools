library(cooltools,lib.loc=Sys.getenv("KDE_LIB"))
set.seed(724)
x <- matrix(runif(2000002),ncol=2)
w <- runif(nrow(x),.1,2)
sigma <- runif(nrow(x),.5,4)/512
invisible(loadNamespace("EBImage"))
for (a in c(2,3,4,5)) {
  f <- tempfile()
  gc()
  Rprof(f,interval=.002,memory.profiling=TRUE)
  for(i in 1:3) invisible(kde2(x,w,512,0:1,0:1,algorithm=a,nthreads=1,
                               sigma=if(a==5) sigma))
  Rprof(NULL)
  cat("Algorithm",a,"\n")
  print(head(summaryRprof(f,memory="both")$by.self,12))
}
