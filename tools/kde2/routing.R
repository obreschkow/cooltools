# Paired medians for weighted histogram. Inputs include partial blocks.
library(cooltools,lib.loc=Sys.getenv("KDE_LIB"))
set.seed(870)
for (kind in c("uniform","cluster","crop","edge")) {
  N <- 2000003L
  x <- matrix(runif(2*N),N)
  if (kind=="cluster") x <- .32 + x*.08
  if (kind=="crop") x <- 1.8*x-.4
  if (kind=="edge") x[N,] <- .5
  w <- runif(N)^12
  run <- function(nt) kde2(x,w,256,0:1,0:1,algorithm=0,nthreads=nt)
  reference <- run(1)
  for (nt in c(1,4,6,8)) {
    stopifnot(identical(reference,run(nt),num.eq=FALSE,single.NA=FALSE))
    t <- numeric(5)
    for(j in 1:5) {
      gc()
      start <- as.numeric(Sys.time())
      invisible(run(nt))
      t[j] <- 1000*(as.numeric(Sys.time())-start)
    }
    cat(kind,nt,median(t),t,sep=",")
    cat("\n")
  }
}
