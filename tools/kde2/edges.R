# Compare the compiled weighted edge path to the original griddata reduction.
library(cooltools,lib.loc=Sys.getenv("KDE_LIB"))
set.seed(726)
for (n in c(7L,128L,513L)) {
  x <- rbind(matrix(runif(2e6),ncol=2),c(0,0),c(1,1),c(.5,.5))
  w <- runif(nrow(x))
  expected <- griddata(x,w,n=n,min=0,max=1,type="density")$field
  actual <- cooltools:::kde2EdgeMass(x,w,0,0,1,1,n,n)/((1/n)*(1/n))
  stopifnot(identical(actual,expected,num.eq=FALSE,single.NA=FALSE))
}
cat("3 weighted griddata checks passed\n")
