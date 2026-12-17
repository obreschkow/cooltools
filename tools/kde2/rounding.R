library(cooltools,lib.loc=Sys.getenv("KDE_LIB"))
set.seed(12)
for (sub in c(1,2,3,7,10,32)) {
  cuts <- 2^(((-100:100)+.5)/sub)
  bw <- c(0,Inf,cuts,cuts*(1-.Machine$double.eps),cuts*(1+.Machine$double.eps),
          runif(1e5,0,50))
  expected <- pmax(pmin(round(sub*log2(pmax(.1,bw))),100),-100)
  expected[bw==0] <- -101
  got <- cooltools:::kde2BandwidthClasses(bw,sub,-100,100,TRUE,FALSE)
  stopifnot(identical(expected,got,num.eq=FALSE))
}
cat("6 bandwidth threshold checks passed\n")
