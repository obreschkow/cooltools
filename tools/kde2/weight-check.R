library(cooltools,lib.loc=Sys.getenv("KDE_LIB"))
set.seed(100)
for (n in c(1L,17L,1000001L)) {
  for(w in list(runif(n),10^runif(n,-300,300),rep(2,n))) {
    scale <- max(w)
    z <- w/scale
    stopifnot(identical(cooltools:::kde2WeightSums(w,scale),c(sum(z),sum(z^2)),num.eq=FALSE))
  }
}
cat("9 Gaussian weight checks passed\n")
