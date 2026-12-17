# Apply to manual vector only. Its native routines are unchanged since
# 9104063. Supply the original R/kde2.R from that revision as argument.
library(cooltools,lib.loc=Sys.getenv("KDE_LIB"))
original <- new.env(parent=asNamespace("cooltools"))
sys.source(commandArgs(TRUE)[1],original)
f <- list(compiler::cmpfun(original$kde2),kde2)
set.seed(723)
x <- matrix(runif(200000),100000)
a <- list(x=x,n=256,xlim=0:1,ylim=0:1,nthreads=1L,algorithm="manual",
          w=runif(1e5,.1,2),sigma=runif(1e5,.5,4)/256,v=x-.5,vmask=x[,1]>.4)
stopifnot(identical(do.call(f[[1]],a),do.call(f[[2]],a),num.eq=FALSE,single.NA=FALSE))
times <- matrix(0,12,2,dimnames=list(NULL,c("start_ms","trial_ms")))
for(i in 1:12) for(j in if(i%%2) 1:2 else 2:1) {
  gc()
  t <- as.numeric(Sys.time())
  invisible(do.call(f[[j]],a))
  times[i,j] <- 1000*(as.numeric(Sys.time())-t)
}
write.csv(times,row.names=FALSE)
