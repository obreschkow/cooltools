# Supplemental paired timings for density. Use only for R-only changes
# sharing the same native library. Full sweeps measure memory separately.
library(cooltools,lib.loc=Sys.getenv("KDE_LIB"))
candidate <- new.env(parent=asNamespace("cooltools"))
sys.source(commandArgs(TRUE)[1],candidate)
functions <- list(kde2,compiler::cmpfun(candidate$kde2))
set.seed(725)
x <- matrix(runif(2e7),ncol=2)
w <- runif(1e7,.1,2)
for (a in 0:3) {
  call <- function(f) f(x,w,512,0:1,0:1,algorithm=a,nthreads=1)
  stopifnot(identical(call(functions[[1]]),call(functions[[2]]),num.eq=FALSE,single.NA=FALSE))
  times <- matrix(0,8,2)
  for (r in 1:8) for (j in if (r%%2) 1:2 else 2:1) {
    gc()
    start <- as.numeric(Sys.time())
    invisible(call(functions[[j]]))
    times[r,j] <- as.numeric(Sys.time())-start
  }
  cat("Algorithm",a,"previous and trial seconds\n")
  print(times)
  cat("Median paired speedup",median(times[,1]/times[,2]),"\n")
}
