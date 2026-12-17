# Large enough to engage the routing and private-count thresholds.
library(cooltools,lib.loc=Sys.getenv("KDE_LIB"))
set.seed(732)
n <- 4200003L
x <- matrix(runif(2*n),n)
for (kind in c("ordinary","crop","edge","cluster")) {
  y <- switch(kind,crop=x*1.2-.1,cluster=.2+.04*x,x)
  if(kind=="edge") y[n,] <- .5
  for(a in 1:3) for(w in list(NULL,rep(.7,n),rep(0,n),runif(n))) {
    run <- function(t) kde2(y,w,256,0:1,0:1,algorithm=a,nthreads=t)
    ref <- run(1)
    for (t in c(4,8)) stopifnot(identical(ref,run(t),num.eq=FALSE,single.NA=FALSE))
  }
}
cat("96 additional parallel checks passed\n")
