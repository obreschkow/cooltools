library(cooltools,lib.loc=Sys.getenv("KDE_LIB"))
set.seed(727)
n <- 1e7
x <- matrix(runif(2*n),n)
w <- runif(n,.1,2)
v <- x-.5
mask <- x[,1]>.4
for(a in 0:3) for(masked in c(FALSE,TRUE)) {
  f <- tempfile()
  run <- function() kde2(x,w,256,0:1,0:1,algorithm=a,v=v,
                          vmask=if(masked) mask,nthreads=1L)
  invisible(run())
  gc()
  Rprof(f,interval=.002)
  for(i in 1:3) invisible(run())
  Rprof(NULL)
  p <- summaryRprof(f)$by.total
  grab <- function(name) {
    z <- p[paste0('"',name,'"'),"total.pct"]
    if(is.na(z)) 0 else z
  }
  cat(a,masked,grab("read.chunk"),grab("kde2SelectCells"),grab("kde2MomentGridRaw"),
      grab("smooth.class"),grab("kde2BaseGrid"),sep=",")
  cat("\n")
}
