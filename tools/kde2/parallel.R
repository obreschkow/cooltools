# Usage: profile, check, or time followed by algorithms, in an isolated library.
library(cooltools,lib.loc=Sys.getenv("KDE_LIB"))
args <- commandArgs(TRUE)
mode <- args[1]
set.seed(725)
if (mode=="check") {
  n <- 1100003L
  x <- matrix(runif(2*n),n)
  w <- runif(n)^12
  w[1:1000] <- 0
  for (kind in c("uniform","cluster","crop","edge","equal","counts")) {
    y <- switch(kind,cluster=.4+.04*x,crop=x*1.4-.2,x)
    if (kind=="edge") y[n,] <- .5
    weights <- switch(kind,counts=NULL,equal=rep(1,n),w)
    for (a in 1:3) {
      run <- function(t) kde2(y,weights,192,0:1,0:1,algorithm=a,nthreads=t)
      ref <- run(1)
      for(t in c(2,4,5,8)) stopifnot(identical(ref,run(t),num.eq=FALSE,single.NA=FALSE))
    }
  }
  cat("72 parallel checks passed\n")
} else {
  n <- 10000000L
  x <- matrix(runif(2*n),n)
  w <- runif(n,.1,2)
  for (a in as.integer(args[-1])) {
    run <- function(t) kde2(x,w,512,0:1,0:1,algorithm=a,nthreads=t)
    if (mode=="profile") {
      f <- tempfile()
      invisible(run(8))
      Rprof(f,interval=.001)
      for(i in 1:10) invisible(run(8))
      Rprof(NULL)
      cat("Algorithm",a,"\n")
      print(head(summaryRprof(f)$by.total,8))
    } else {
      for(t in c(1,2,4,8)) {
        path <- tempfile()
        saveRDS(run(t),path,compress=FALSE)
        times <- replicate(7,{
          gc()
          start <- as.numeric(Sys.time())
          invisible(run(t))
          (as.numeric(Sys.time())-start)*1000
        })
        cat(a,t,unname(tools::md5sum(path)),median(times),times,sep=",")
        cat("\n")
      }
    }
  }
}
