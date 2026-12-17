# Supplemental same-input density timing and output checks across installed
# trial builds. Run after a complete 48-case sweep. Alternate process order.
library(cooltools,lib.loc=Sys.getenv("KDE_LIB"))
args <- commandArgs(TRUE)
set.seed(725)
N <- as.integer(args[1])
x <- matrix(runif(2*N),N)
w <- runif(N,.1,2)
for (a in as.integer(args[-1])) {
  run <- function() kde2(x,w,512,0:1,0:1,algorithm=a,nthreads=1L,
                         sigma=if(a==5) w/512)
  f <- tempfile()
  saveRDS(run(),f,compress=FALSE)
  times <- numeric(5)
  for (k in 1:5) {
    gc()
    start <- as.numeric(Sys.time())
    invisible(run())
    times[k] <- (as.numeric(Sys.time())-start)*1000
  }
  cat(a,unname(tools::md5sum(f)),median(times),times,sep=",")
  cat("\n")
}
