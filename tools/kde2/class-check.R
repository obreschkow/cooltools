library(cooltools,lib.loc=Sys.getenv("KDE_LIB"))
for (x in list(c(-1,3,3,0,-1,1),c(1,1,1),c(0,4095,4094),numeric())) {
  z <- cooltools:::kde2ClassGroups(x,-1,100)
  if (any(x>100)) z <- cooltools:::kde2ClassGroups(x,0,4095)
  stopifnot(identical(z$classes, unique(x)), identical(z$group,match(x,unique(x))))
}
for (x in list(c(1,NA_real_),1.25,Inf,NaN,101)) {
  stopifnot(is.null(cooltools:::kde2ClassGroups(x,-1,100)))
}
stopifnot(is.null(cooltools:::kde2ClassGroups(1,0,4096)))
cat("10 class grouping checks passed\n")
