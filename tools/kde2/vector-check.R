# Compare whole serialized results against the unmodified ceb0aea build.
library(cooltools,lib.loc=Sys.getenv("KDE_LIB"))
set.seed(745)
for (kind in c("uniform","boundary","crop","unweighted","missing","integer","constant","chunk")) {
  n <- if(kind=="chunk") 1000017L else 10003L
  x <- matrix(runif(2*n),n)
  v <- x-.5
  mask <- x[,1]>.4
  w <- runif(n,.1,2)
  if(kind=="boundary") x[1:3,] <- c(0,.5,1)
  if(kind=="crop") x <- x*1.5-.25
  if(kind=="unweighted") w <- NULL
  if(kind=="constant") w[] <- .7
  if(kind=="missing") v[1:4,1] <- c(NaN,Inf,NA,-Inf)
  if(kind=="integer") v <- round(v*100L)
  if(kind=="integer") storage.mode(v) <- "integer"
  for(a in 0:3) for(m in c(FALSE,TRUE)) {
    out <- kde2(x,w,64,0:1,0:1,algorithm=a,v=v,vmask=if(m) mask,nthreads=1L)
    f <- tempfile()
    saveRDS(out,f,compress=FALSE)
    cat(kind,a,m,unname(tools::md5sum(f)),sep=","); cat("\n")
  }
}
