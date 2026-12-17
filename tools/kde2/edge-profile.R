library(cooltools,lib.loc=Sys.getenv("KDE_LIB"))
set.seed(725)
x <- matrix(runif(2e7),ncol=2)
w <- runif(1e7,.1,2)
for(a in c(0,3)){
 gc()
 f <- tempfile()
 Rprof(f,interval=.005)
 invisible(kde2(x,w,1024,0:1,0:1,algorithm=a,nthreads=1))
 Rprof(NULL)
 cat("Algorithm",a,"\n")
 print(head(summaryRprof(f)$by.self,8))
}
